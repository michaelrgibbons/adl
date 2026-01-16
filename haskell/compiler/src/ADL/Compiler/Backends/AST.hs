{-# LANGUAGE OverloadedStrings #-}
module ADL.Compiler.Backends.AST(
  AstFlags(..),
  AstStage(..),
  IntermediateOutput(..),
  OutputSet,
  allOutputs,
  parseOutputSet,
  generate,
  generatePipelineIntermediates,
  -- Roundtrip compilation from intermediate JSON
  loadSModulesFromJsonFiles,
  resolveAndCheckFromSModules,
  loadModule0sFromJsonFiles,
  module0sToSModules,
  ) where

import qualified Data.Map as Map
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Aeson as JSON
import qualified Data.Aeson.Encode.Pretty as JSON
import qualified Data.Vector as V
import qualified Data.HashMap.Strict as HM
import qualified Data.Scientific as S
import qualified ADL.Core.StringMap as SM
import Data.Text.Lazy.Builder
import System.FilePath((</>), takeDirectory)
import System.Directory(createDirectoryIfMissing)

import Control.Monad
import Control.Monad.Trans

import ADL.Compiler.EIO
import ADL.Compiler.AST
import ADL.Compiler.Processing
import ADL.Compiler.Primitive
import ADL.Compiler.Utils
import ADL.Compiler.ExternalAST(moduleNameToA2, moduleToA2, module0ToJson, smoduleToJson, rmoduleToJson, loadCtxDebugToJson, moduleResolutionInfoToJson, smoduleFromJson, module0FromJson)

import ADL.Core.Value
import ADL.Utils.IndentedCode(Code)

import qualified ADL.Sys.Adlast as A2
import qualified ADL.Compiler.Backends.Java as J
import qualified ADL.Compiler.Backends.Java.Internal as JI

-- | Stage to output
data AstStage
  = Stage_LoadCtx    -- ^ Output load context debug info
  | Stage_Parsed     -- ^ Output Module0 (before annotation merge)
  | Stage_Merged     -- ^ Output SModule (after annotation merge, before resolution)
  | Stage_Resolved   -- ^ Output RModule (after type resolution) - default
  deriving (Eq, Show)

-- | Which intermediate files to output
data IntermediateOutput
  = Out_LoadCtx   -- ^ load-ctx.json
  | Out_Module0   -- ^ {module}.module0.json
  | Out_SModule   -- ^ {module}.smodule.json
  | Out_RModule   -- ^ {module}.rmodule.json (internal format)
  | Out_Ast       -- ^ {module}.ast.json (sys.adlast format)
  | Out_JavaCode  -- ^ {decl}.java.code.json (Code structure before rendering)
  deriving (Eq, Ord, Show, Enum, Bounded)

type OutputSet = Set.Set IntermediateOutput

allOutputs :: OutputSet
allOutputs = Set.fromList [minBound..maxBound]

-- | Parse comma-separated stage names
parseOutputSet :: String -> Either String OutputSet
parseOutputSet s = do
  let names = words $ map (\c -> if c == ',' then ' ' else c) s
  outputs <- traverse parseOne names
  return $ Set.fromList outputs
  where
    parseOne n = case parseIntermediateOutput n of
      Just o  -> Right o
      Nothing -> Left $ "Unknown stage: " ++ n ++ ". Valid stages: load-ctx,module0,smodule,rmodule,ast,java-code"

parseIntermediateOutput :: String -> Maybe IntermediateOutput
parseIntermediateOutput s = case s of
  "load-ctx"  -> Just Out_LoadCtx
  "module0"   -> Just Out_Module0
  "smodule"   -> Just Out_SModule
  "rmodule"   -> Just Out_RModule
  "ast"       -> Just Out_Ast
  "java-code" -> Just Out_JavaCode
  _           -> Nothing

data AstFlags = AstFlags {
  astf_combinedModuleFile :: Maybe FilePath,
  astf_stage :: AstStage
  }

-- JSON output in sorted keyname order for reproducible tests
encodeDef :: JSON.Config
encodeDef = JSON.defConfig{JSON.confCompare=compare}

writeModuleFile :: (FilePath -> LBS.ByteString -> IO ()) ->
                   RModule ->
                   EIO a ()
writeModuleFile fileWriter m = do
  let adlast = moduleToA2 m
      v = adlToJson adlast
      fpath =  T.unpack (T.intercalate "." (unModuleName (m_name m) )) ++ ".json"

  liftIO $ fileWriter fpath (JSON.encodePretty' encodeDef v)

generate :: AdlFlags -> AstFlags -> FileWriter -> [ModuleName] -> EIOT ()
generate af astFlags fileWriter moduleNames = case astf_combinedModuleFile astFlags of
  Nothing -> generateIndividualModuleFiles af astFlags fileWriter moduleNames
  (Just file) -> generateCombinedModuleFile af (fileWriter file) moduleNames

generateIndividualModuleFiles :: AdlFlags -> AstFlags -> FileWriter -> [ModuleName] -> EIOT ()
generateIndividualModuleFiles af astFlags fileWriter moduleNames = case astf_stage astFlags of
  Stage_Resolved -> generateResolvedModules af fileWriter moduleNames
  _ -> eioError "Only --stage=resolved is supported for module names. Use file paths with other stages."

generateResolvedModules :: AdlFlags -> FileWriter -> [ModuleName] -> EIOT ()
generateResolvedModules af fileWriter moduleNames = do
  lc <- buildLoadContext af
  allModules <- catchAllExceptions $ loadAndCheckRModules lc moduleNames
  catchAllExceptions $ forM_ moduleNames $ \moduleName -> do
    let rm = Map.lookup moduleName allModules
    case rm of
      Just rm -> writeModuleFile fileWriter rm
      Nothing -> pure ()

-- Write a combined single json file containing the specified modules, and all of the
-- ADL files upon which they depend. The json in the file will have type
--    StringMap<AST.Module>
generateCombinedModuleFile :: AdlFlags -> (LBS.ByteString -> IO ()) -> [ModuleName] -> EIOT ()
generateCombinedModuleFile af writeFile moduleNames = do
  lc <- buildLoadContext af
  allModules <- catchAllExceptions $ loadAndCheckRModules lc moduleNames
  let modulesByName = mconcat (map keyedModule (Map.elems allModules))
  liftIO $ writeFile (JSON.encodePretty' JSON.defConfig (adlToJson modulesByName))
  where
    keyedModule m = SM.singleton (moduleNameToA2 (m_name m)) (moduleToA2 (fullyScopedModule m))

-- ============================================================================
-- Pipeline Intermediates Generation
-- ============================================================================

-- | Generate all pipeline intermediate outputs for a list of files
-- Outputs:
--   load-ctx.json          - Module finding debug info
--   {module}.module0.json  - Parsed AST (pre-annotation merge, internal field names) - requested files only
--   {module}.smodule.json  - Merged AST (post-annotation merge, internal field names) - ALL modules (incl. deps)
--   {module}.rmodule.json  - Resolved AST (internal field names for 1:1 comparison) - ALL modules (incl. deps)
--   {module}.ast.json      - Resolved AST (official sys.adlast schema) - ALL modules (incl. deps)
generatePipelineIntermediates :: AdlFlags -> FilePath -> OutputSet -> [FilePath] -> EIOT ()
generatePipelineIntermediates af outputDir outputs filePaths = do
  liftIO $ createDirectoryIfMissing True outputDir
  
  -- Build load context with debug info
  (lc, lcDebug) <- buildLoadContextWithDebug af
  
  -- Write load context debug info (if requested)
  when (Set.member Out_LoadCtx outputs) $
    liftIO $ LBS.writeFile (outputDir </> "load-ctx.json") 
      (JSON.encodePretty' encodeDef (loadCtxDebugToJson lcDebug))
  
  -- Process each requested file for module0 (raw parsed stage)
  moduleResolutions <- forM filePaths $ \fpath -> do
    (m0, debugInfo) <- loadModule0 lc fpath
    when (Set.member Out_Module0 outputs) $ do
      let moduleName = T.unpack (T.intercalate "." (unModuleName (m0_name m0)))
      liftIO $ LBS.writeFile (outputDir </> moduleName ++ ".module0.json")
        (JSON.encodePretty' encodeDef (module0ToJson m0))
    return debugInfo
  
  -- Load all SModules (needed if any downstream stage is requested)
  let needsSModules = any (`Set.member` outputs) [Out_SModule, Out_RModule, Out_Ast]
  smm <- if needsSModules
         then loadSModulesFromFiles lc filePaths
         else return Map.empty
  
  -- Stage 2: Write SModule for ALL modules (if requested)
  when (Set.member Out_SModule outputs) $
    forM_ (Map.elems smm) $ \sm -> do
      let moduleName = T.unpack (T.intercalate "." (unModuleName (m_name sm)))
      liftIO $ LBS.writeFile (outputDir </> moduleName ++ ".smodule.json")
        (JSON.encodePretty' encodeDef (smoduleToJson sm))
  
  -- Stage 3: Resolve to RModules (if needed)
  let needsRModules = any (`Set.member` outputs) [Out_RModule, Out_Ast]
  when needsRModules $ do
    rmm <- catchAllExceptions $ checkRModules smm
    forM_ (Map.elems rmm) $ \rm -> do
      let moduleName = T.unpack (T.intercalate "." (unModuleName (m_name rm)))
      -- Write internal field names version (.rmodule.json)
      when (Set.member Out_RModule outputs) $
        liftIO $ LBS.writeFile (outputDir </> moduleName ++ ".rmodule.json")
          (JSON.encodePretty' encodeDef (rmoduleToJson rm))
      -- Write official sys.adlast schema version (.ast.json)
      when (Set.member Out_Ast outputs) $ do
        let adlast = moduleToA2 rm
        liftIO $ LBS.writeFile (outputDir </> moduleName ++ ".ast.json")
          (JSON.encodePretty' encodeDef (adlToJson adlast))
  
  -- Update load context with module resolutions (if we're outputting it)
  when (Set.member Out_LoadCtx outputs) $ do
    let lcDebugFinal = lcDebug { lcd_moduleResolutions = moduleResolutions }
    liftIO $ LBS.writeFile (outputDir </> "load-ctx.json")
      (JSON.encodePretty' encodeDef (loadCtxDebugToJson lcDebugFinal))
  
  -- Stage 4: Generate Java Code (if requested)
  when (Set.member Out_JavaCode outputs) $ do
    -- Need RModules if we don't have them already
    rmm <- if needsRModules 
           then catchAllExceptions $ checkRModules smm
           else catchAllExceptions $ checkRModules =<< loadSModulesFromFiles lc filePaths
    -- Get module names from the file paths
    let moduleNames = Map.keys rmm
    let jf = JI.JavaFlags {
          JI.jf_libDir = "",  -- Not needed for code generation
          JI.jf_codeGenProfile = J.defaultCodeGenProfile,
          JI.jf_package = JI.javaPackage "adl",
          JI.jf_includeRuntime = False
        }
    codeMap <- J.generateCodeFromRModules jf moduleNames rmm
    -- Write each Code to JSON
    forM_ (Map.toList codeMap) $ \(fpath, code) -> do
      let jsonPath = outputDir </> fpath ++ ".code.json"
      liftIO $ createDirectoryIfMissing True (takeDirectory jsonPath)
      liftIO $ LBS.writeFile jsonPath (JSON.encodePretty' encodeDef (JSON.toJSON code))
      
-- Helper to load SModules from file paths
loadSModulesFromFiles :: LoadCtx -> [FilePath] -> EIOT SModuleMap
loadSModulesFromFiles lc = foldM loadf Map.empty
  where
    loadf smm fpath = do
      (_sm, smm') <- loadFile lc fpath smm
      pure smm'

-- ============================================================================
-- Roundtrip Compilation from Intermediate JSON
-- ============================================================================

-- | Load SModules from JSON files
-- This allows roundtrip testing: serialize SModule to JSON, load it back, continue compilation
loadSModulesFromJsonFiles :: [FilePath] -> EIOT SModuleMap
loadSModulesFromJsonFiles jsonPaths = do
  smodules <- forM jsonPaths $ \path -> do
    content <- liftIO $ LBS.readFile path
    case JSON.eitherDecode content of
      Left err -> eioError $ T.pack $ "Failed to parse JSON from " ++ path ++ ": " ++ err
      Right jsonVal -> case smoduleFromJson jsonVal of
        Left err -> eioError $ T.pack $ "Failed to parse SModule from " ++ path ++ ": " ++ err
        Right sm -> return sm
  -- Build map from module name to SModule
  return $ Map.fromList [(m_name sm, sm) | sm <- smodules]

-- | Resolve and check SModules to RModules
-- This continues compilation from the SModule stage
resolveAndCheckFromSModules :: SModuleMap -> EIOT RModuleMap
resolveAndCheckFromSModules = checkRModules

-- | Load Module0s from JSON files
-- This allows roundtrip testing: serialize Module0 to JSON, load it back, continue compilation
loadModule0sFromJsonFiles :: [FilePath] -> EIOT [(ModuleName, Module0 Decl0)]
loadModule0sFromJsonFiles jsonPaths = do
  modules <- forM jsonPaths $ \path -> do
    content <- liftIO $ LBS.readFile path
    case JSON.eitherDecode content of
      Left err -> eioError $ T.pack $ "Failed to parse JSON from " ++ path ++ ": " ++ err
      Right jsonVal -> case module0FromJson jsonVal of
        Left err -> eioError $ T.pack $ "Failed to parse Module0 from " ++ path ++ ": " ++ err
        Right m0 -> return (m0_name m0, m0)
  return modules

-- | Convert Module0s to SModules and continue compilation
-- This continues compilation from the Module0 stage
module0sToSModules :: [(ModuleName, Module0 Decl0)] -> EIOT SModuleMap
module0sToSModules m0s = do
  smodules <- forM m0s $ \(_, m0) -> do
    sm <- module0ToSModule m0
    return (m_name sm, sm)
  return $ Map.fromList smodules
