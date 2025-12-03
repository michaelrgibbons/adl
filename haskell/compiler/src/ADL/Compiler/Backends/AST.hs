{-# LANGUAGE OverloadedStrings #-}
module ADL.Compiler.Backends.AST(
  AstFlags(..),
  AstStage(..),
  generate,
  generatePipelineIntermediates,
  -- Roundtrip compilation from intermediate JSON
  loadSModulesFromJsonFiles,
  resolveAndCheckFromSModules,
  loadModule0sFromJsonFiles,
  module0sToSModules,
  ) where

import qualified Data.Map as Map
import qualified Data.Text as T
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Aeson as JSON
import qualified Data.Aeson.Encode.Pretty as JSON
import qualified Data.Vector as V
import qualified Data.HashMap.Strict as HM
import qualified Data.Scientific as S
import qualified ADL.Core.StringMap as SM
import Data.Text.Lazy.Builder
import System.FilePath((</>))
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

import qualified ADL.Sys.Adlast as A2

-- | Stage to output
data AstStage
  = Stage_LoadCtx    -- ^ Output load context debug info
  | Stage_Parsed     -- ^ Output Module0 (before annotation merge)
  | Stage_Merged     -- ^ Output SModule (after annotation merge, before resolution)
  | Stage_Resolved   -- ^ Output RModule (after type resolution) - default
  deriving (Eq, Show)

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
generatePipelineIntermediates :: AdlFlags -> FilePath -> [FilePath] -> EIOT ()
generatePipelineIntermediates af outputDir filePaths = do
  liftIO $ createDirectoryIfMissing True outputDir
  
  -- Build load context with debug info
  (lc, lcDebug) <- buildLoadContextWithDebug af
  
  -- Write load context debug info
  liftIO $ LBS.writeFile (outputDir </> "load-ctx.json") 
    (JSON.encodePretty' encodeDef (loadCtxDebugToJson lcDebug))
  
  -- Process each requested file for module0 (raw parsed stage)
  moduleResolutions <- forM filePaths $ \fpath -> do
    -- Stage 1: Parse to Module0 (only for requested files)
    (m0, debugInfo) <- loadModule0 lc fpath
    let moduleName = T.unpack (T.intercalate "." (unModuleName (m0_name m0)))
    liftIO $ LBS.writeFile (outputDir </> moduleName ++ ".module0.json")
      (JSON.encodePretty' encodeDef (module0ToJson m0))
    return debugInfo
  
  -- Load all SModules for resolution (this also loads dependencies)
  smm <- loadSModulesFromFiles lc filePaths
  
  -- Stage 2: Write SModule for ALL modules (including dependencies like sys.annotations)
  forM_ (Map.elems smm) $ \sm -> do
    let moduleName = T.unpack (T.intercalate "." (unModuleName (m_name sm)))
    liftIO $ LBS.writeFile (outputDir </> moduleName ++ ".smodule.json")
      (JSON.encodePretty' encodeDef (smoduleToJson sm))
  
  -- Stage 3: Resolve to RModules
  rmm <- catchAllExceptions $ checkRModules smm
  forM_ (Map.elems rmm) $ \rm -> do
    let moduleName = T.unpack (T.intercalate "." (unModuleName (m_name rm)))
    -- Write internal field names version (.rmodule.json)
    liftIO $ LBS.writeFile (outputDir </> moduleName ++ ".rmodule.json")
      (JSON.encodePretty' encodeDef (rmoduleToJson rm))
    -- Write official sys.adlast schema version (.ast.json)
    let adlast = moduleToA2 rm
    liftIO $ LBS.writeFile (outputDir </> moduleName ++ ".ast.json")
      (JSON.encodePretty' encodeDef (adlToJson adlast))
  
  -- Update load context debug with module resolutions
  let lcDebugFinal = lcDebug { lcd_moduleResolutions = moduleResolutions }
  liftIO $ LBS.writeFile (outputDir </> "load-ctx.json")
    (JSON.encodePretty' encodeDef (loadCtxDebugToJson lcDebugFinal))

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
