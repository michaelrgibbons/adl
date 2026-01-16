{-# LANGUAGE OverloadedStrings #-}
module Main where
import Test.Hspec

import Data.Monoid
import qualified Data.Map as Map
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Aeson.Encode.Pretty as JSON
import System.FilePath(takeDirectory,(</>),combine)
import System.Directory(getTemporaryDirectory,removeDirectoryRecursive,getCurrentDirectory,setCurrentDirectory)
import System.IO.Temp(createTempDirectory)
import Control.Concurrent.STM.TVar(newTVar,readTVar,modifyTVar',TVar)
import Control.Concurrent.STM(atomically)
import Control.Monad(forM_)
import Control.Monad.Trans(liftIO)

import ADL.Utils.FileDiff
import qualified Data.Text as T

import HaskellCustomTypes

import ADL.Compiler.EIO
import ADL.Compiler.Utils
import ADL.Compiler.AST(m_name, unModuleName)
import ADL.Compiler.Processing(AdlFlags(..),defaultAdlFlags, parseModuleName)
import ADL.Compiler.ExternalAST(moduleToA2, rmoduleToJson, smoduleToJson)
import qualified ADL.Compiler.ExternalAST
import ADL.Core.Value(adlToJson)
import PackageFile(packageDepsFromPackageFile)


import qualified ADL.Compiler.Backends.Verify as V
import qualified ADL.Compiler.Backends.Haskell as H
import qualified ADL.Compiler.Backends.Cpp as CPP
import qualified ADL.Compiler.Backends.AST as AST
import qualified ADL.Compiler.Backends.Java as J
import qualified ADL.Compiler.Backends.Javascript as JS
import qualified ADL.Compiler.Backends.Typescript as TS
import qualified ADL.Compiler.Backends.Rust as RS

data CodeGenResult = MatchOutput
                   | CompilerFailed T.Text
                   | OutputDiff FilePath FilePath [(FilePath,FileDiff)]
   deriving (Eq)

instance Show CodeGenResult where
  show MatchOutput = "matching output"
  show (CompilerFailed t) = "compiler failure: " ++ T.unpack t
  show (OutputDiff expected actual diffs ) = "diff " ++ actual ++ "/ " ++ expected ++ "/ (details: " ++ show diffs ++ ")"

adlFlags = defaultAdlFlags {
  af_getPackageDeps=packageDepsFromPackageFile
}

processCompilerOutput :: FilePath -> FilePath -> Either T.Text () -> IO CodeGenResult
processCompilerOutput _ tempDir (Left err) = do
  removeDirectoryRecursive tempDir
  return (CompilerFailed err)
processCompilerOutput epath tempDir (Right ()) = do
  diffs <- diffTree epath tempDir
  case diffs of
    [] -> do
      removeDirectoryRecursive tempDir
      return MatchOutput
    _ -> do
      cwd <- getCurrentDirectory
      return (OutputDiff (cwd </> epath) tempDir diffs)

runVerifyBackend :: [FilePath] -> [String] -> IO CodeGenResult
runVerifyBackend ipath moduleNameStrs = do
  let af =  adlFlags{af_searchPath=[stdsrc] <> ipath}
  er <- unEIO $ do
    moduleNames <- mapM parseModuleName moduleNameStrs
    V.verify af moduleNames
  case er of
   (Left err) -> return (CompilerFailed err)
   (Right ()) -> return MatchOutput

runHaskellBackend :: [FilePath] -> [String] -> FilePath -> IO CodeGenResult
runHaskellBackend ipaths moduleNameStrs epath = do
  tdir <- getTemporaryDirectory
  tempDir <- createTempDirectory tdir "adl.test."
  let af =  adlFlags{af_searchPath=ipaths,af_mergeFileExtensions=["adl-hs"]}
      hf =  H.HaskellFlags
        { H.hf_modulePrefix = "ADL"
        , H.hf_includeRuntime = Nothing
        , H.hf_runtimePackage = "ADL.Core"
        }
      fileWriter = writeOutputFile (OutputArgs (\_-> return ()) False tempDir Nothing)
  er <- unEIO $ do
    moduleNames <- mapM parseModuleName moduleNameStrs
    H.generate af hf fileWriter getCustomType moduleNames
  processCompilerOutput epath tempDir er

runCppBackend :: [FilePath] -> [String] -> FilePath -> FilePath -> IO CodeGenResult
runCppBackend ipaths moduleNameStrs epath iprefix = do
  tdir <- getTemporaryDirectory
  tempDir <- createTempDirectory tdir "adl.test."
  let af =  adlFlags{af_searchPath=ipaths,af_mergeFileExtensions=["adl-cpp"]}
      cf = CPP.CppFlags {
        CPP.cf_incFilePrefix = iprefix,
        CPP.cf_includeRelops = True
        }
      fileWriter = writeOutputFile (OutputArgs (\_-> return ()) False tempDir Nothing)
  er <- unEIO $ do
    moduleNames <- mapM parseModuleName moduleNameStrs
    CPP.generate af cf fileWriter moduleNames
  processCompilerOutput epath tempDir er

runCppBackend1 :: String -> IO CodeGenResult
runCppBackend1 moduleName = runCppBackend [ipath,stdsrc] [moduleName] epath ""
  where
    ipath = moduleName <> "/input"
    epath = moduleName <> "/cpp-output"

runAstBackend :: [FilePath] -> [String] -> FilePath -> IO CodeGenResult
runAstBackend ipath moduleNameStrs epath = do
  tdir <- getTemporaryDirectory
  tempDir <- createTempDirectory tdir "adl.test."
  let af = adlFlags{af_searchPath=[stdsrc] <> ipath,af_mergeFileExtensions=[".ann"]}
      bf = AST.AstFlags Nothing AST.Stage_Resolved
      fileWriter = writeOutputFile (OutputArgs (\_-> return ()) False tempDir Nothing)
  er <- unEIO $ do
    moduleNames <- mapM parseModuleName moduleNameStrs
    AST.generate af bf fileWriter moduleNames
  processCompilerOutput epath tempDir er

-- | Generate pipeline intermediate outputs for a list of file paths
-- Uses .ann merge file extensions (same as ast backend)
runPipelineIntermediates :: [FilePath] -> [FilePath] -> FilePath -> IO CodeGenResult
runPipelineIntermediates ipaths filePaths epath = do
  tdir <- getTemporaryDirectory
  tempDir <- createTempDirectory tdir "adl.pipeline."
  let af = adlFlags{af_searchPath=[stdsrc] <> ipaths, af_mergeFileExtensions=[".ann"]}
  er <- unEIO $ AST.generatePipelineIntermediates af tempDir AST.allOutputs filePaths
  processCompilerOutput epath tempDir er

-- | Load SModule JSON files and produce AST output (roundtrip test)
-- This validates that the SModule JSON captures enough info to continue compilation
-- First arg: smodule.json files for modules to OUTPUT (will be compared against expected)
-- Second arg: smodule.json files for DEPENDENCIES only (needed for resolution but not output)
-- Third arg: expected output directory
runRoundtripFromSModule :: [FilePath] -> [FilePath] -> FilePath -> IO CodeGenResult
runRoundtripFromSModule outputModuleJsonPaths depModuleJsonPaths epath = do
  tdir <- getTemporaryDirectory
  tempDir <- createTempDirectory tdir "adl.roundtrip."
  er <- unEIO $ do
    -- Load all SModules from JSON (both output modules and dependencies)
    smm <- AST.loadSModulesFromJsonFiles (outputModuleJsonPaths ++ depModuleJsonPaths)
    -- Track which modules to output
    outputModules <- AST.loadSModulesFromJsonFiles outputModuleJsonPaths
    let outputModuleNames = Map.keys outputModules
    -- Resolve to RModules
    rmm <- AST.resolveAndCheckFromSModules smm
    -- Write AST output only for the output modules
    forM_ outputModuleNames $ \moduleName -> do
      case Map.lookup moduleName rmm of
        Just rm -> do
          let fpath = T.unpack (T.intercalate "." (unModuleName (m_name rm))) ++ ".json"
          let adlast = moduleToA2 rm
          let v = adlToJson adlast
          liftIO $ LBS.writeFile (tempDir </> fpath) (JSON.encodePretty' JSON.defConfig v)
        Nothing -> return ()
  processCompilerOutput epath tempDir er

-- | Load SModule JSON files and produce pipeline intermediates (rmodule.json and ast.json)
-- This validates that smodule.json captures enough info to regenerate later-stage intermediates
-- Only compares .rmodule.json and .ast.json files (not module0.json, smodule.json, or load-ctx.json)
runRoundtripPipelineIntermediates :: [FilePath] -> FilePath -> IO CodeGenResult
runRoundtripPipelineIntermediates smoduleJsonPaths epath = do
  tdir <- getTemporaryDirectory
  tempDir <- createTempDirectory tdir "adl.roundtrip.pi."
  er <- unEIO $ do
    -- Load all SModules from JSON
    smm <- AST.loadSModulesFromJsonFiles smoduleJsonPaths
    -- Resolve to RModules
    rmm <- AST.resolveAndCheckFromSModules smm
    -- Write rmodule.json and ast.json for all modules
    forM_ (Map.elems rmm) $ \rm -> do
      let moduleName = T.unpack (T.intercalate "." (unModuleName (m_name rm)))
      -- Write internal field names version (.rmodule.json)
      liftIO $ LBS.writeFile (tempDir </> moduleName ++ ".rmodule.json")
        (JSON.encodePretty' JSON.defConfig (rmoduleToJson rm))
      -- Write official sys.adlast schema version (.ast.json)
      let adlast = moduleToA2 rm
      liftIO $ LBS.writeFile (tempDir </> moduleName ++ ".ast.json")
        (JSON.encodePretty' JSON.defConfig (adlToJson adlast))
  -- Filter comparison to only include rmodule.json and ast.json files
  processCompilerOutputFiltered [".rmodule.json", ".ast.json"] epath tempDir er
  where
    rmoduleToJson = ADL.Compiler.ExternalAST.rmoduleToJson

-- | Load Module0 JSON files and produce pipeline intermediates (smodule.json, rmodule.json, ast.json)
-- This validates that module0.json captures enough info to regenerate later-stage intermediates
-- First arg: module0.json files to load and convert (these are the modules we compare)
-- Second arg: smodule.json files for dependencies (e.g., sys.annotations which is from stdlib)
runRoundtripFromModule0 :: [FilePath] -> [FilePath] -> FilePath -> IO CodeGenResult
runRoundtripFromModule0 module0JsonPaths depSmoduleJsonPaths epath = do
  tdir <- getTemporaryDirectory
  tempDir <- createTempDirectory tdir "adl.roundtrip.m0."
  er <- unEIO $ do
    -- Load all Module0s from JSON
    m0s <- AST.loadModule0sFromJsonFiles module0JsonPaths
    -- Convert to SModules (these are the modules from module0)
    smmFromM0 <- AST.module0sToSModules m0s
    -- Load dependency SModules directly
    smmDeps <- AST.loadSModulesFromJsonFiles depSmoduleJsonPaths
    -- Combine them (module0-derived modules + dependencies)
    let smm = Map.union smmFromM0 smmDeps
    -- Track which modules came from module0 (these are the ones we'll output)
    let outputModuleNames = Map.keys smmFromM0
    -- Resolve to RModules
    rmm <- AST.resolveAndCheckFromSModules smm
    -- Write smodule.json, rmodule.json, and ast.json for modules from module0
    forM_ outputModuleNames $ \mn -> do
      case Map.lookup mn smmFromM0 of
        Just sm -> do
          let moduleName = T.unpack (T.intercalate "." (unModuleName (m_name sm)))
          -- Write smodule.json
          liftIO $ LBS.writeFile (tempDir </> moduleName ++ ".smodule.json")
            (JSON.encodePretty' JSON.defConfig (smoduleToJson sm))
        Nothing -> return ()
      case Map.lookup mn rmm of
        Just rm -> do
          let moduleName = T.unpack (T.intercalate "." (unModuleName (m_name rm)))
          -- Write rmodule.json
          liftIO $ LBS.writeFile (tempDir </> moduleName ++ ".rmodule.json")
            (JSON.encodePretty' JSON.defConfig (rmoduleToJson rm))
          -- Write ast.json
          let adlast = moduleToA2 rm
          liftIO $ LBS.writeFile (tempDir </> moduleName ++ ".ast.json")
            (JSON.encodePretty' JSON.defConfig (adlToJson adlast))
        Nothing -> return ()
    -- Return the module names we processed
    return outputModuleNames
  case er of
    Left err -> do
      removeDirectoryRecursive tempDir
      return (CompilerFailed err)
    Right outputModuleNames -> do
      -- Filter comparison to only include files for output modules
      let suffixes = concatMap (\mn -> 
            let n = T.unpack (T.intercalate "." (unModuleName mn))
            in [n ++ ".smodule.json", n ++ ".rmodule.json", n ++ ".ast.json"]) 
            outputModuleNames
      diffs <- diffTree epath tempDir
      let filteredDiffs = filter (\(fp, _) -> any (`isSuffixOf` fp) suffixes) diffs
      case filteredDiffs of
        [] -> do
          removeDirectoryRecursive tempDir
          return MatchOutput
        _ -> do
          cwd <- getCurrentDirectory
          return (OutputDiff (cwd </> epath) tempDir filteredDiffs)
  where
    smoduleToJson = ADL.Compiler.ExternalAST.smoduleToJson
    rmoduleToJson = ADL.Compiler.ExternalAST.rmoduleToJson
    isSuffixOf suffix str = suffix == drop (length str - length suffix) str

-- | Process compiler output, only comparing files matching specific suffixes
processCompilerOutputFiltered :: [String] -> FilePath -> FilePath -> Either T.Text () -> IO CodeGenResult
processCompilerOutputFiltered suffixes epath tempDir (Left err) = do
  removeDirectoryRecursive tempDir
  return (CompilerFailed err)
processCompilerOutputFiltered suffixes epath tempDir (Right ()) = do
  diffs <- diffTreeFiltered suffixes epath tempDir
  case diffs of
    [] -> do
      removeDirectoryRecursive tempDir
      return MatchOutput
    _ -> do
      cwd <- getCurrentDirectory
      return (OutputDiff (cwd </> epath) tempDir diffs)

-- | Diff two directory trees, only comparing files with specific suffixes
diffTreeFiltered :: [String] -> FilePath -> FilePath -> IO [(FilePath, FileDiff)]
diffTreeFiltered suffixes dir1 dir2 = do
  diffs <- diffTree dir1 dir2
  return $ filter (\(fp, _) -> any (`isSuffixOf` fp) suffixes) diffs
  where
    isSuffixOf suffix str = suffix == drop (length str - length suffix) str

-- | Load SModule JSON files and produce Haskell output (roundtrip test)
runRoundtripHaskellBackend :: [FilePath] -> [FilePath] -> [String] -> FilePath -> IO CodeGenResult
runRoundtripHaskellBackend outputModuleJsonPaths depModuleJsonPaths moduleNameStrs epath = do
  tdir <- getTemporaryDirectory
  tempDir <- createTempDirectory tdir "adl.roundtrip.hs."
  let hf = H.HaskellFlags
        { H.hf_modulePrefix = "ADL"
        , H.hf_includeRuntime = Nothing
        , H.hf_runtimePackage = "ADL.Core"
        }
      fileWriter = writeOutputFile (OutputArgs (\_-> return ()) False tempDir Nothing)
  er <- unEIO $ do
    smm <- AST.loadSModulesFromJsonFiles (outputModuleJsonPaths ++ depModuleJsonPaths)
    rmm <- AST.resolveAndCheckFromSModules smm
    moduleNames <- mapM parseModuleName moduleNameStrs
    H.generateFromRModules hf fileWriter getCustomType moduleNames rmm
  processCompilerOutput epath tempDir er

-- | Load SModule JSON files and produce C++ output (roundtrip test)
runRoundtripCppBackend :: [FilePath] -> [FilePath] -> [String] -> FilePath -> FilePath -> IO CodeGenResult
runRoundtripCppBackend outputModuleJsonPaths depModuleJsonPaths moduleNameStrs epath iprefix = do
  tdir <- getTemporaryDirectory
  tempDir <- createTempDirectory tdir "adl.roundtrip.cpp."
  let cf = CPP.CppFlags
        { CPP.cf_incFilePrefix = iprefix
        , CPP.cf_includeRelops = True
        }
      fileWriter = writeOutputFile (OutputArgs (\_-> return ()) False tempDir Nothing)
  er <- unEIO $ do
    smm <- AST.loadSModulesFromJsonFiles (outputModuleJsonPaths ++ depModuleJsonPaths)
    rmm <- AST.resolveAndCheckFromSModules smm
    moduleNames <- mapM parseModuleName moduleNameStrs
    CPP.generateFromRModules cf fileWriter moduleNames rmm
  processCompilerOutput epath tempDir er

-- | Load SModule JSON files and produce Java output (roundtrip test)
runRoundtripJavaBackend :: [FilePath] -> [FilePath] -> [String] -> FilePath -> (J.JavaFlags -> J.JavaFlags) -> IO CodeGenResult
runRoundtripJavaBackend outputModuleJsonPaths depModuleJsonPaths moduleNameStrs epath updateflags = do
  tdir <- getTemporaryDirectory
  tempDir <- createTempDirectory tdir "adl.roundtrip.java."
  let jf = J.JavaFlags
        { J.jf_libDir = "LIBDIR"
        , J.jf_package = J.javaPackage "adl"
        , J.jf_includeRuntime = False
        , J.jf_codeGenProfile = J.defaultCodeGenProfile
        }
      fileWriter = writeOutputFile (OutputArgs (\_-> return ()) False tempDir Nothing)
  er <- unEIO $ do
    smm <- AST.loadSModulesFromJsonFiles (outputModuleJsonPaths ++ depModuleJsonPaths)
    rmm <- AST.resolveAndCheckFromSModules smm
    moduleNames <- mapM parseModuleName moduleNameStrs
    J.generateFromRModules (updateflags jf) fileWriter moduleNames rmm
  processCompilerOutput epath tempDir er

-- | Load SModule JSON files and produce TypeScript output (roundtrip test)
runRoundtripTsBackend :: (TS.TypescriptFlags -> TS.TypescriptFlags) -> [FilePath] -> [FilePath] -> [String] -> FilePath -> IO CodeGenResult
runRoundtripTsBackend flagsfn outputModuleJsonPaths depModuleJsonPaths moduleNameStrs epath = do
  tdir <- getTemporaryDirectory
  tempDir <- createTempDirectory tdir "adl.roundtrip.ts."
  let tf = flagsfn $ TS.TypescriptFlags
        { TS.tsStyle = TS.Tsc
        , TS.tsIncludeRuntime = False
        , TS.tsIncludeResolver = True  -- Include resolver for roundtrip tests
        , TS.tsRuntimeDir = ""
        , TS.tsLibDir = "../../../haskell/compiler/lib"
        , TS.tsExcludeAst = False
        , TS.tsExcludedAstAnnotations = Nothing
        }
      fileWriter = writeOutputFile (OutputArgs (\_ -> return ()) False tempDir Nothing)
  er <- unEIO $ do
    smm <- AST.loadSModulesFromJsonFiles (outputModuleJsonPaths ++ depModuleJsonPaths)
    rmm <- AST.resolveAndCheckFromSModules smm
    moduleNames <- mapM parseModuleName moduleNameStrs
    TS.generateFromRModules tf fileWriter moduleNames rmm
  processCompilerOutput epath tempDir er

-- | Load SModule JSON files and produce Rust output (roundtrip test)
runRoundtripRsBackend :: [FilePath] -> [FilePath] -> [String] -> FilePath -> T.Text -> IO CodeGenResult
runRoundtripRsBackend outputModuleJsonPaths depModuleJsonPaths moduleNameStrs epath rsModule = do
  tdir <- getTemporaryDirectory
  tempDir <- createTempDirectory tdir "adl.roundtrip.rs."
  let rf = RS.RustFlags
        { RS.rs_libDir = "."
        , RS.rs_module = RS.rustScopedName rsModule
        , RS.rs_runtimeModule = RS.rustScopedName "adlrt"
        , RS.rs_includeRuntime = False
        }
      fileWriter = writeOutputFile (OutputArgs (\_ -> return ()) False tempDir Nothing)
  er <- unEIO $ do
    smm <- AST.loadSModulesFromJsonFiles (outputModuleJsonPaths ++ depModuleJsonPaths)
    rmm <- AST.resolveAndCheckFromSModules smm
    moduleNames <- mapM parseModuleName moduleNameStrs
    RS.generateFromRModules rf fileWriter moduleNames rmm
  processCompilerOutput epath tempDir er

runJavaBackend :: [FilePath] -> [String] -> FilePath -> (J.JavaFlags -> J.JavaFlags) -> IO CodeGenResult
runJavaBackend ipaths moduleNameStrs epath updateflags = do
  tdir <- getTemporaryDirectory
  tempDir <- createTempDirectory tdir "adl.test."
  let af = adlFlags{af_searchPath=ipaths,af_mergeFileExtensions=["adl-java"]}
      jf = J.JavaFlags {
        J.jf_libDir = "LIBDIR",
        J.jf_package = J.javaPackage "adl",
        J.jf_includeRuntime = False,
        J.jf_codeGenProfile = J.defaultCodeGenProfile
        }
      fileWriter = writeOutputFile (OutputArgs (\_-> return ()) False tempDir Nothing)
  er <- unEIO $ do
    moduleNames <- mapM parseModuleName moduleNameStrs
    J.generate af (updateflags jf) fileWriter moduleNames
  processCompilerOutput epath tempDir er

withJavaOutputPackage :: T.Text -> J.JavaFlags -> J.JavaFlags
withJavaOutputPackage package flags = flags{J.jf_package=J.javaPackage package}

runJavaBackend1 :: String -> IO CodeGenResult
runJavaBackend1 moduleName = runJavaBackend [ipath,stdsrc] [moduleName] epath id
  where
    ipath = moduleName </> "input"
    epath = moduleName </> "java-output"

runJsBackend :: [FilePath] -> [String] -> FilePath -> IO CodeGenResult
runJsBackend ipaths moduleNameStrs epath = do
  tdir <- getTemporaryDirectory
  tempDir <- createTempDirectory tdir "adl.test."
  let af = adlFlags{af_searchPath=ipaths,af_mergeFileExtensions=[]}
      jf = JS.JavascriptFlags {}
      fileWriter = writeOutputFile (OutputArgs (\_-> return ()) False tempDir Nothing)
  er <- unEIO $ do
      moduleNames <- mapM parseModuleName moduleNameStrs
      JS.generate af jf fileWriter moduleNames
  processCompilerOutput epath tempDir er

runTsBackend :: (TS.TypescriptFlags -> TS.TypescriptFlags) -> [FilePath] -> [String] -> FilePath -> IO CodeGenResult
runTsBackend flagsfn ipaths moduleNameStrs epath = do
  tdir <- getTemporaryDirectory
  tempDir <- createTempDirectory tdir "adlt.test."
  let af = adlFlags{af_searchPath=ipaths,af_mergeFileExtensions=[]}
      js = flagsfn $ TS.TypescriptFlags {
        TS.tsStyle=TS.Tsc,
        TS.tsIncludeRuntime=False,
        TS.tsIncludeResolver=True,
        TS.tsRuntimeDir="",
        TS.tsLibDir="../../../haskell/compiler/lib",
        TS.tsExcludeAst=False,
        TS.tsExcludedAstAnnotations=Nothing
      }
      fileWriter = writeOutputFile (OutputArgs (\_ -> return ()) False tempDir Nothing)
  er <- unEIO $ do
    moduleNames <- mapM parseModuleName moduleNameStrs
    TS.generate af js fileWriter moduleNames
  processCompilerOutput epath tempDir er

runRsBackend :: [FilePath] -> [String] -> FilePath -> T.Text -> IO CodeGenResult
runRsBackend ipaths moduleNameStrs epath rsModule = do
  tdir <- getTemporaryDirectory
  tempDir <- createTempDirectory tdir "adlt.test."
  let af = adlFlags{af_searchPath=ipaths,af_mergeFileExtensions=["adl-rs"]}
      js = RS.RustFlags {
        RS.rs_libDir = ".",
        RS.rs_module = RS.rustScopedName rsModule,
        RS.rs_runtimeModule = RS.rustScopedName "adlrt",
        RS.rs_includeRuntime = False
      }
      fileWriter = writeOutputFile (OutputArgs (\_ -> return ()) False tempDir Nothing)
  er <- unEIO $ do
    moduleNames <- mapM parseModuleName moduleNameStrs
    RS.generate af js fileWriter moduleNames
  processCompilerOutput epath tempDir er

stdsrc :: FilePath
stdsrc = "../../../haskell/compiler/lib/adl"

stdfiles, stdHsCustomTypes, stdCppCustomTypes :: [FilePath]
stdfiles = map (combine stdsrc) ["sys/types.adl", "sys/adlast.adl", "sys/dynamic.adl"]
stdHsCustomTypes = ["../../compiler/lib/adl/sys/types/hs-custom-types.json"]
stdCppCustomTypes = ["../../compiler/lib/adl/sys/types/cpp-custom-types.json"]

stdModules :: [String]
stdModules = ["sys.types", "sys.adlast", "sys.dynamic"]

runTests :: IO ()
runTests = do
  resultvar <- atomically $ newTVar []
  let collectResults = collectResults1 resultvar

  hspec $ afterAll_ (printRsyncCommands resultvar) $ do
  describe "adlc verify backend" $ do
    it "aborts with error for duplicate definitions of a name" $ do
      runVerifyBackend ["test8/input"] ["test"]
        `shouldReturn` (CompilerFailed "multiple definitions for X")
    it "aborts with error for inconsistent versioned/unversioned definitions of a name" $ do
      runVerifyBackend ["test9/input"] ["test"]
        `shouldReturn` (CompilerFailed "inconsistent version/unversioned definitions for X")
    it "succeeds for correctly numbered versions of a name" $ do
      runVerifyBackend ["test10/input"] ["test"]
        `shouldReturn` MatchOutput
    it "aborts with error for inconsistently numbered versions of a name" $ do
      runVerifyBackend ["test11/input"] ["test"]
        `shouldReturn` (CompilerFailed "inconsistent version numbers for X")
    it "aborts with error for duplicate field names in structs and unions" $ do
      runVerifyBackend ["test12/input"] ["test"]
        `shouldReturn` (CompilerFailed "In module Test :\nduplicate definition of field v in struct X\n  duplicate definition of field v in union Y")
    it "aborts with error for duplicate type parameter names in all decl types" $ do
      runVerifyBackend ["test13/input"] ["test"]
        `shouldReturn` (CompilerFailed "In module Test :\nduplicate definition of type parameter a in struct X\n  duplicate definition of type parameter b in union Y\n  duplicate definition of type parameter t in type alias A\n  duplicate definition of type parameter t in newtype B")
    it "aborts with error for type constructors applied to incorrect numbers of arguments" $ do
      runVerifyBackend ["test19/input"] ["test"]
        `shouldReturn` (CompilerFailed "In module test :\ntype X doesn't take arguments\n  type constructor Pair expected 2 arguments, but was passed 1")
    it "aborts with error with extra content at end of module file" $ do
      runVerifyBackend ["test28/input"] ["test28"]
        `shouldReturn` (CompilerFailed "\"test28/input/test28.adl\" (line 4, column 1):\nunexpected 's'\nexpecting space, \"//\" or end of input")

  describe "adlc haskell backend" $ do
    it "generates expected code for an empty module" $ do
      collectResults (runHaskellBackend [stdsrc, "test1/input"] ["test1"] "test1/hs-output")
        `shouldReturn` MatchOutput
    it "generates expected code for various structures" $ do
      collectResults (runHaskellBackend [stdsrc, "test2/input"] ["test2"] "test2/hs-output" )
        `shouldReturn` MatchOutput
    it "generates expected code for structures with default overrides" $ do
      collectResults (runHaskellBackend [stdsrc, "test3/input"] ["test3"] "test3/hs-output" )
        `shouldReturn` MatchOutput
    it "generates expected code for custom type mappings" $ do
      collectResults (runHaskellBackend [stdsrc, "test4/input"] ["test4/input/test4"] "test4/hs-output")
          `shouldReturn` MatchOutput
    it "generates expected code for various unions" $ do
      collectResults (runHaskellBackend [stdsrc, "test5/input"] ["test5"] "test5/hs-output" )
        `shouldReturn` MatchOutput
    it "generates expected code for the standard library" $ do
      collectResults (runHaskellBackend [stdsrc, "test6/input"] (stdModules <> ["test6"]) "test6/hs-output")
          `shouldReturn` MatchOutput
    it "generates expected code for type aliases and newtypes" $ do
      collectResults (runHaskellBackend [stdsrc, "test7/input"] ["test7"] "test7/hs-output" )
        `shouldReturn` MatchOutput
    it "Generates code correctly for mutually recursive types" $ do
      collectResults (runHaskellBackend [stdsrc, "test18/input"] ["test18"] "test18/hs-output" )
        `shouldReturn` MatchOutput
    it "Correctly uses specified serialisation field names" $ do
      collectResults (runHaskellBackend [stdsrc, "test20/input"] ["test20"] "test20/hs-output" )
        `shouldReturn` MatchOutput
    it "generated code for type token primitives" $ do
      collectResults (runHaskellBackend [stdsrc, "test24/input"] ["test24"] "test24/hs-output" )
        `shouldReturn` MatchOutput
    it "Generates the correct code for the picture demo" $ do
      collectResults (runHaskellBackend [stdsrc, "demo1/input"] ["picture"] "demo1/hs-output" )
        `shouldReturn` MatchOutput
    it "generates correct keys for stringmap literals" $ do
      collectResults (runHaskellBackend [stdsrc, "test29/input"] ["test29"] "test29/hs-output" )
        `shouldReturn` MatchOutput

  describe "adlc ast backend" $ do
    it "generates expected json serialisation for each type of decl" $ do
      collectResults (runAstBackend ["test15/input"] ["test"] "test15/ast-output")
        `shouldReturn` MatchOutput
    it "generates expected json serialisation for custom annotation types" $ do
      collectResults (runAstBackend ["test21/input"] ["test"] "test21/ast-output")
        `shouldReturn` MatchOutput
    it "follows package references" $ do
      collectResults (runAstBackend ["test31/input/package-a"] ["a.test", "b.foo", "b.bar"] "test31/ast-output")
        `shouldReturn` MatchOutput

  describe "adlc pipeline-intermediates" $ do
    it "generates pipeline-intermediates for test1 (empty module)" $ do
      collectResults (runPipelineIntermediates ["test1/input"] ["test1/input/test1.adl"] "test1/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "generates pipeline-intermediates for test2 (various structures)" $ do
      collectResults (runPipelineIntermediates ["test2/input"] ["test2/input/test2.adl"] "test2/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "generates pipeline-intermediates for test3 (default overrides)" $ do
      collectResults (runPipelineIntermediates ["test3/input"] ["test3/input/test3.adl"] "test3/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "generates pipeline-intermediates for test4 (custom type mappings)" $ do
      collectResults (runPipelineIntermediates ["test4/input"] ["test4/input/test4.adl"] "test4/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "generates pipeline-intermediates for test5 (various unions)" $ do
      collectResults (runPipelineIntermediates ["test5/input"] ["test5/input/test5.adl"] "test5/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "generates pipeline-intermediates for test6 (nullable/stdlib)" $ do
      collectResults (runPipelineIntermediates ["test6/input"] ["test6/input/test6.adl"] "test6/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "generates pipeline-intermediates for test7 (aliases and newtypes)" $ do
      collectResults (runPipelineIntermediates ["test7/input"] ["test7/input/test7.adl"] "test7/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "generates pipeline-intermediates for test10 (versioned definitions)" $ do
      collectResults (runPipelineIntermediates ["test10/input"] ["test10/input/test.adl"] "test10/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "generates pipeline-intermediates for test14 (reserved words)" $ do
      collectResults (runPipelineIntermediates ["test14/input"] ["test14/input/test14.adl"] "test14/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "generates pipeline-intermediates for test15 (all decl types)" $ do
      collectResults (runPipelineIntermediates ["test15/input"] ["test15/input/test.adl"] "test15/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "generates pipeline-intermediates for test16 (include prefix)" $ do
      collectResults (runPipelineIntermediates ["test16/input"] ["test16/input/test.adl", "test16/input/test2.adl"] "test16/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "generates pipeline-intermediates for test17 (typedef expansion)" $ do
      collectResults (runPipelineIntermediates ["test17/input"] ["test17/input/test17.adl"] "test17/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "generates pipeline-intermediates for test18 (mutually recursive)" $ do
      collectResults (runPipelineIntermediates ["test18/input"] ["test18/input/test18.adl"] "test18/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "generates pipeline-intermediates for test20 (serialized names)" $ do
      collectResults (runPipelineIntermediates ["test20/input"] ["test20/input/test20.adl"] "test20/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "generates pipeline-intermediates for test21 (custom annotation types)" $ do
      collectResults (runPipelineIntermediates ["test21/input"] ["test21/input/test.adl"] "test21/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "generates pipeline-intermediates for test22 (package annotations)" $ do
      collectResults (runPipelineIntermediates ["test22/input"] ["test22/input/test22a.adl", "test22/input/test22b.adl"] "test22/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "generates pipeline-intermediates for test23 (docstrings)" $ do
      collectResults (runPipelineIntermediates ["test23/input"] ["test23/input/test23.adl"] "test23/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "generates pipeline-intermediates for test24 (type tokens)" $ do
      collectResults (runPipelineIntermediates ["test24/input"] ["test24/input/test24.adl"] "test24/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "generates pipeline-intermediates for test25 (cross-module aliases)" $ do
      collectResults (runPipelineIntermediates ["test25/input"] ["test25/input/admin.adl"] "test25/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "generates pipeline-intermediates for test26 (internal tag)" $ do
      collectResults (runPipelineIntermediates ["test26/input"] ["test26/input/test26.adl"] "test26/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "generates pipeline-intermediates for test27 (same name types)" $ do
      collectResults (runPipelineIntermediates ["test27/input"] ["test27/input/test27.adl", "test27/input/test27a.adl"] "test27/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "generates pipeline-intermediates for test29 (stringmap literals)" $ do
      collectResults (runPipelineIntermediates ["test29/input"] ["test29/input/test29.adl"] "test29/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "generates pipeline-intermediates for test30 (template params)" $ do
      collectResults (runPipelineIntermediates ["test30/input"] ["test30/input/test30.adl"] "test30/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "generates pipeline-intermediates for test31 (package refs)" $ do
      collectResults (runPipelineIntermediates ["test31/input/package-a"] ["test31/input/package-a/a/test.adl"] "test31/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "generates pipeline-intermediates for demo1 (picture demo)" $ do
      collectResults (runPipelineIntermediates ["demo1/input"] ["demo1/input/picture.adl"] "demo1/pipeline-intermediates")
        `shouldReturn` MatchOutput

  describe "adlc roundtrip from smodule.json" $ do
    it "test15: load smodule.json -> resolve -> produces same AST output" $ do
      collectResults (runRoundtripFromSModule
        ["test15/pipeline-intermediates/test.smodule.json"]  -- modules to output
        ["test15/pipeline-intermediates/sys.annotations.smodule.json"]  -- deps only
        "test15/ast-output")
        `shouldReturn` MatchOutput
    it "test21: load smodule.json -> resolve -> produces same AST output" $ do
      collectResults (runRoundtripFromSModule
        ["test21/pipeline-intermediates/test.smodule.json"]  -- modules to output
        ["test21/pipeline-intermediates/sys.annotations.smodule.json"]  -- deps only
        "test21/ast-output")
        `shouldReturn` MatchOutput
    it "test31: load smodule.json with package refs -> resolve -> produces same AST output" $ do
      collectResults (runRoundtripFromSModule
        [ "test31/pipeline-intermediates/a.test.smodule.json"  -- modules to output
        , "test31/pipeline-intermediates/b.foo.smodule.json"
        , "test31/pipeline-intermediates/b.bar.smodule.json"
        ]
        ["test31/pipeline-intermediates/sys.annotations.smodule.json"]  -- deps only
        "test31/ast-output")
        `shouldReturn` MatchOutput

  -- ============================================================================
  -- ROUNDTRIP TESTS: smodule.json -> pipeline intermediates
  -- These test that smodule.json captures enough info to regenerate rmodule.json and ast.json
  -- ============================================================================
  
  describe "roundtrip: smodule.json -> pipeline intermediates (rmodule.json, ast.json)" $ do
    it "test1: roundtrip intermediates" $ do
      collectResults (runRoundtripPipelineIntermediates
        ["test1/pipeline-intermediates/test1.smodule.json", "test1/pipeline-intermediates/sys.annotations.smodule.json"]
        "test1/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "test2: roundtrip intermediates" $ do
      collectResults (runRoundtripPipelineIntermediates
        ["test2/pipeline-intermediates/test2.smodule.json", "test2/pipeline-intermediates/sys.annotations.smodule.json"]
        "test2/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "test3: roundtrip intermediates" $ do
      collectResults (runRoundtripPipelineIntermediates
        ["test3/pipeline-intermediates/test3.smodule.json", "test3/pipeline-intermediates/sys.annotations.smodule.json"]
        "test3/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "test4: roundtrip intermediates" $ do
      collectResults (runRoundtripPipelineIntermediates
        ["test4/pipeline-intermediates/test4.smodule.json", "test4/pipeline-intermediates/sys.annotations.smodule.json", "test4/pipeline-intermediates/sys.types.smodule.json"]
        "test4/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "test5: roundtrip intermediates" $ do
      collectResults (runRoundtripPipelineIntermediates
        ["test5/pipeline-intermediates/test5.smodule.json", "test5/pipeline-intermediates/sys.annotations.smodule.json"]
        "test5/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "test6: roundtrip intermediates" $ do
      collectResults (runRoundtripPipelineIntermediates
        ["test6/pipeline-intermediates/test6.smodule.json", "test6/pipeline-intermediates/sys.annotations.smodule.json", "test6/pipeline-intermediates/sys.types.smodule.json"]
        "test6/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "test7: roundtrip intermediates" $ do
      collectResults (runRoundtripPipelineIntermediates
        ["test7/pipeline-intermediates/test7.smodule.json", "test7/pipeline-intermediates/sys.annotations.smodule.json"]
        "test7/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "test10: roundtrip intermediates" $ do
      collectResults (runRoundtripPipelineIntermediates
        ["test10/pipeline-intermediates/Test.smodule.json", "test10/pipeline-intermediates/sys.annotations.smodule.json"]
        "test10/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "test14: roundtrip intermediates" $ do
      collectResults (runRoundtripPipelineIntermediates
        ["test14/pipeline-intermediates/test14.smodule.json", "test14/pipeline-intermediates/sys.annotations.smodule.json"]
        "test14/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "test15: roundtrip intermediates" $ do
      collectResults (runRoundtripPipelineIntermediates
        ["test15/pipeline-intermediates/test.smodule.json", "test15/pipeline-intermediates/sys.annotations.smodule.json"]
        "test15/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "test16: roundtrip intermediates" $ do
      collectResults (runRoundtripPipelineIntermediates
        ["test16/pipeline-intermediates/test.smodule.json", "test16/pipeline-intermediates/test2.smodule.json", "test16/pipeline-intermediates/sys.annotations.smodule.json"]
        "test16/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "test17: roundtrip intermediates" $ do
      collectResults (runRoundtripPipelineIntermediates
        ["test17/pipeline-intermediates/test17.smodule.json", "test17/pipeline-intermediates/sys.annotations.smodule.json"]
        "test17/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "test18: roundtrip intermediates" $ do
      collectResults (runRoundtripPipelineIntermediates
        ["test18/pipeline-intermediates/test18.smodule.json", "test18/pipeline-intermediates/sys.annotations.smodule.json"]
        "test18/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "test20: roundtrip intermediates" $ do
      collectResults (runRoundtripPipelineIntermediates
        ["test20/pipeline-intermediates/test20.smodule.json", "test20/pipeline-intermediates/sys.annotations.smodule.json"]
        "test20/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "test21: roundtrip intermediates" $ do
      collectResults (runRoundtripPipelineIntermediates
        ["test21/pipeline-intermediates/test.smodule.json", "test21/pipeline-intermediates/sys.annotations.smodule.json"]
        "test21/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "test22: roundtrip intermediates" $ do
      collectResults (runRoundtripPipelineIntermediates
        ["test22/pipeline-intermediates/test22a.smodule.json", "test22/pipeline-intermediates/test22b.smodule.json", "test22/pipeline-intermediates/sys.annotations.smodule.json", "test22/pipeline-intermediates/adlc.config.java.smodule.json"]
        "test22/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "test23: roundtrip intermediates" $ do
      collectResults (runRoundtripPipelineIntermediates
        ["test23/pipeline-intermediates/test23.smodule.json", "test23/pipeline-intermediates/sys.annotations.smodule.json", "test23/pipeline-intermediates/adlc.config.typescript.smodule.json"]
        "test23/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "test24: roundtrip intermediates" $ do
      collectResults (runRoundtripPipelineIntermediates
        ["test24/pipeline-intermediates/test24.smodule.json", "test24/pipeline-intermediates/sys.annotations.smodule.json"]
        "test24/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "test25: roundtrip intermediates" $ do
      collectResults (runRoundtripPipelineIntermediates
        ["test25/pipeline-intermediates/admin.smodule.json", "test25/pipeline-intermediates/sys.annotations.smodule.json"]
        "test25/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "test26: roundtrip intermediates" $ do
      collectResults (runRoundtripPipelineIntermediates
        ["test26/pipeline-intermediates/test26.smodule.json", "test26/pipeline-intermediates/sys.annotations.smodule.json"]
        "test26/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "test27: roundtrip intermediates" $ do
      collectResults (runRoundtripPipelineIntermediates
        ["test27/pipeline-intermediates/test27.smodule.json", "test27/pipeline-intermediates/test27a.smodule.json", "test27/pipeline-intermediates/sys.annotations.smodule.json"]
        "test27/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "test29: roundtrip intermediates" $ do
      collectResults (runRoundtripPipelineIntermediates
        ["test29/pipeline-intermediates/test29.smodule.json", "test29/pipeline-intermediates/sys.annotations.smodule.json"]
        "test29/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "test30: roundtrip intermediates" $ do
      collectResults (runRoundtripPipelineIntermediates
        ["test30/pipeline-intermediates/test30.smodule.json", "test30/pipeline-intermediates/sys.annotations.smodule.json"]
        "test30/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "test31: roundtrip intermediates" $ do
      collectResults (runRoundtripPipelineIntermediates
        ["test31/pipeline-intermediates/a.test.smodule.json", "test31/pipeline-intermediates/b.foo.smodule.json", "test31/pipeline-intermediates/b.bar.smodule.json", "test31/pipeline-intermediates/sys.annotations.smodule.json"]
        "test31/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "demo1: roundtrip intermediates" $ do
      collectResults (runRoundtripPipelineIntermediates
        ["demo1/pipeline-intermediates/picture.smodule.json", "demo1/pipeline-intermediates/sys.annotations.smodule.json"]
        "demo1/pipeline-intermediates")
        `shouldReturn` MatchOutput

  -- ============================================================================
  -- ROUNDTRIP TESTS: module0.json -> pipeline intermediates
  -- These test that module0.json captures enough info to regenerate smodule.json, rmodule.json and ast.json
  -- ============================================================================
  
  describe "roundtrip: module0.json -> pipeline intermediates (smodule.json, rmodule.json, ast.json)" $ do
    it "test1: roundtrip from module0" $ do
      collectResults (runRoundtripFromModule0
        ["test1/pipeline-intermediates/test1.module0.json"]
        ["test1/pipeline-intermediates/sys.annotations.smodule.json"]
        "test1/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "test2: roundtrip from module0" $ do
      collectResults (runRoundtripFromModule0
        ["test2/pipeline-intermediates/test2.module0.json"]
        ["test2/pipeline-intermediates/sys.annotations.smodule.json"]
        "test2/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "test3: roundtrip from module0" $ do
      collectResults (runRoundtripFromModule0
        ["test3/pipeline-intermediates/test3.module0.json"]
        ["test3/pipeline-intermediates/sys.annotations.smodule.json"]
        "test3/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "test4: roundtrip from module0" $ do
      collectResults (runRoundtripFromModule0
        ["test4/pipeline-intermediates/test4.module0.json"]
        ["test4/pipeline-intermediates/sys.annotations.smodule.json", "test4/pipeline-intermediates/sys.types.smodule.json"]
        "test4/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "test5: roundtrip from module0" $ do
      collectResults (runRoundtripFromModule0
        ["test5/pipeline-intermediates/test5.module0.json"]
        ["test5/pipeline-intermediates/sys.annotations.smodule.json"]
        "test5/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "test6: roundtrip from module0" $ do
      collectResults (runRoundtripFromModule0
        ["test6/pipeline-intermediates/test6.module0.json"]
        ["test6/pipeline-intermediates/sys.annotations.smodule.json", "test6/pipeline-intermediates/sys.types.smodule.json"]
        "test6/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "test7: roundtrip from module0" $ do
      collectResults (runRoundtripFromModule0
        ["test7/pipeline-intermediates/test7.module0.json"]
        ["test7/pipeline-intermediates/sys.annotations.smodule.json"]
        "test7/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "test10: roundtrip from module0" $ do
      collectResults (runRoundtripFromModule0
        ["test10/pipeline-intermediates/Test.module0.json"]
        ["test10/pipeline-intermediates/sys.annotations.smodule.json"]
        "test10/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "test14: roundtrip from module0" $ do
      collectResults (runRoundtripFromModule0
        ["test14/pipeline-intermediates/test14.module0.json"]
        ["test14/pipeline-intermediates/sys.annotations.smodule.json"]
        "test14/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "test15: roundtrip from module0" $ do
      collectResults (runRoundtripFromModule0
        ["test15/pipeline-intermediates/test.module0.json"]
        ["test15/pipeline-intermediates/sys.annotations.smodule.json"]
        "test15/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "test16: roundtrip from module0" $ do
      collectResults (runRoundtripFromModule0
        ["test16/pipeline-intermediates/test.module0.json", "test16/pipeline-intermediates/test2.module0.json"]
        ["test16/pipeline-intermediates/sys.annotations.smodule.json"]
        "test16/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "test17: roundtrip from module0" $ do
      collectResults (runRoundtripFromModule0
        ["test17/pipeline-intermediates/test17.module0.json"]
        ["test17/pipeline-intermediates/sys.annotations.smodule.json"]
        "test17/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "test18: roundtrip from module0" $ do
      collectResults (runRoundtripFromModule0
        ["test18/pipeline-intermediates/test18.module0.json"]
        ["test18/pipeline-intermediates/sys.annotations.smodule.json"]
        "test18/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "test20: roundtrip from module0" $ do
      collectResults (runRoundtripFromModule0
        ["test20/pipeline-intermediates/test20.module0.json"]
        ["test20/pipeline-intermediates/sys.annotations.smodule.json"]
        "test20/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "test21: roundtrip from module0" $ do
      collectResults (runRoundtripFromModule0
        ["test21/pipeline-intermediates/test.module0.json"]
        ["test21/pipeline-intermediates/sys.annotations.smodule.json"]
        "test21/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "test22: roundtrip from module0" $ do
      collectResults (runRoundtripFromModule0
        ["test22/pipeline-intermediates/test22a.module0.json", "test22/pipeline-intermediates/test22b.module0.json"]
        ["test22/pipeline-intermediates/sys.annotations.smodule.json", "test22/pipeline-intermediates/adlc.config.java.smodule.json"]
        "test22/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "test23: roundtrip from module0" $ do
      collectResults (runRoundtripFromModule0
        ["test23/pipeline-intermediates/test23.module0.json"]
        ["test23/pipeline-intermediates/sys.annotations.smodule.json", "test23/pipeline-intermediates/adlc.config.typescript.smodule.json"]
        "test23/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "test24: roundtrip from module0" $ do
      collectResults (runRoundtripFromModule0
        ["test24/pipeline-intermediates/test24.module0.json"]
        ["test24/pipeline-intermediates/sys.annotations.smodule.json"]
        "test24/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "test25: roundtrip from module0" $ do
      collectResults (runRoundtripFromModule0
        ["test25/pipeline-intermediates/admin.module0.json"]
        ["test25/pipeline-intermediates/sys.annotations.smodule.json"]
        "test25/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "test26: roundtrip from module0" $ do
      collectResults (runRoundtripFromModule0
        ["test26/pipeline-intermediates/test26.module0.json"]
        ["test26/pipeline-intermediates/sys.annotations.smodule.json"]
        "test26/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "test27: roundtrip from module0" $ do
      collectResults (runRoundtripFromModule0
        ["test27/pipeline-intermediates/test27.module0.json", "test27/pipeline-intermediates/test27a.module0.json"]
        ["test27/pipeline-intermediates/sys.annotations.smodule.json"]
        "test27/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "test29: roundtrip from module0" $ do
      collectResults (runRoundtripFromModule0
        ["test29/pipeline-intermediates/test29.module0.json"]
        ["test29/pipeline-intermediates/sys.annotations.smodule.json"]
        "test29/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "test30: roundtrip from module0" $ do
      collectResults (runRoundtripFromModule0
        ["test30/pipeline-intermediates/test30.module0.json"]
        ["test30/pipeline-intermediates/sys.annotations.smodule.json"]
        "test30/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "test31: roundtrip from module0" $ do
      collectResults (runRoundtripFromModule0
        ["test31/pipeline-intermediates/a.test.module0.json"]
        ["test31/pipeline-intermediates/sys.annotations.smodule.json", "test31/pipeline-intermediates/b.foo.smodule.json", "test31/pipeline-intermediates/b.bar.smodule.json"]
        "test31/pipeline-intermediates")
        `shouldReturn` MatchOutput
    it "demo1: roundtrip from module0" $ do
      collectResults (runRoundtripFromModule0
        ["demo1/pipeline-intermediates/picture.module0.json"]
        ["demo1/pipeline-intermediates/sys.annotations.smodule.json"]
        "demo1/pipeline-intermediates")
        `shouldReturn` MatchOutput

  -- ============================================================================
  -- ROUNDTRIP TESTS: smodule.json -> AST output
  -- ============================================================================
  
  describe "roundtrip: smodule.json -> ast-output" $ do
    it "test15: roundtrip to ast-output" $ do
      collectResults (runRoundtripFromSModule
        ["test15/pipeline-intermediates/test.smodule.json"]
        ["test15/pipeline-intermediates/sys.annotations.smodule.json"]
        "test15/ast-output")
        `shouldReturn` MatchOutput
    it "test21: roundtrip to ast-output" $ do
      collectResults (runRoundtripFromSModule
        ["test21/pipeline-intermediates/test.smodule.json"]
        ["test21/pipeline-intermediates/sys.annotations.smodule.json"]
        "test21/ast-output")
        `shouldReturn` MatchOutput
    it "test31: roundtrip to ast-output" $ do
      collectResults (runRoundtripFromSModule
        ["test31/pipeline-intermediates/a.test.smodule.json", "test31/pipeline-intermediates/b.foo.smodule.json", "test31/pipeline-intermediates/b.bar.smodule.json"]
        ["test31/pipeline-intermediates/sys.annotations.smodule.json"]
        "test31/ast-output")
        `shouldReturn` MatchOutput

  -- ============================================================================
  -- ROUNDTRIP TESTS: smodule.json -> code generation backends
  -- Note: Only test cases WITHOUT backend-specific merge files (.adl-hs, .adl-cpp, etc.)
  -- ============================================================================
  
  -- Note: test6 is excluded because it includes stdModules which have special requirements
  -- Tests with backend-specific merge files (test2, test4, test5, test18, demo1) are excluded
  
  describe "roundtrip: smodule.json -> Haskell" $ do
    it "test1: roundtrip to hs-output" $ do
      collectResults (runRoundtripHaskellBackend
        ["test1/pipeline-intermediates/test1.smodule.json"]
        ["test1/pipeline-intermediates/sys.annotations.smodule.json"]
        ["test1"]
        "test1/hs-output")
        `shouldReturn` MatchOutput
    it "test3: roundtrip to hs-output" $ do
      collectResults (runRoundtripHaskellBackend
        ["test3/pipeline-intermediates/test3.smodule.json"]
        ["test3/pipeline-intermediates/sys.annotations.smodule.json"]
        ["test3"]
        "test3/hs-output")
        `shouldReturn` MatchOutput
    it "test7: roundtrip to hs-output" $ do
      collectResults (runRoundtripHaskellBackend
        ["test7/pipeline-intermediates/test7.smodule.json"]
        ["test7/pipeline-intermediates/sys.annotations.smodule.json"]
        ["test7"]
        "test7/hs-output")
        `shouldReturn` MatchOutput
    it "test20: roundtrip to hs-output" $ do
      collectResults (runRoundtripHaskellBackend
        ["test20/pipeline-intermediates/test20.smodule.json"]
        ["test20/pipeline-intermediates/sys.annotations.smodule.json"]
        ["test20"]
        "test20/hs-output")
        `shouldReturn` MatchOutput
    it "test24: roundtrip to hs-output" $ do
      collectResults (runRoundtripHaskellBackend
        ["test24/pipeline-intermediates/test24.smodule.json"]
        ["test24/pipeline-intermediates/sys.annotations.smodule.json"]
        ["test24"]
        "test24/hs-output")
        `shouldReturn` MatchOutput
    it "test29: roundtrip to hs-output" $ do
      collectResults (runRoundtripHaskellBackend
        ["test29/pipeline-intermediates/test29.smodule.json"]
        ["test29/pipeline-intermediates/sys.annotations.smodule.json"]
        ["test29"]
        "test29/hs-output")
        `shouldReturn` MatchOutput

  describe "roundtrip: smodule.json -> C++" $ do
    it "test1: roundtrip to cpp-output" $ do
      collectResults (runRoundtripCppBackend
        ["test1/pipeline-intermediates/test1.smodule.json"]
        ["test1/pipeline-intermediates/sys.annotations.smodule.json"]
        ["test1"]
        "test1/cpp-output"
        "")
        `shouldReturn` MatchOutput
    it "test3: roundtrip to cpp-output" $ do
      collectResults (runRoundtripCppBackend
        ["test3/pipeline-intermediates/test3.smodule.json"]
        ["test3/pipeline-intermediates/sys.annotations.smodule.json"]
        ["test3"]
        "test3/cpp-output"
        "")
        `shouldReturn` MatchOutput
    it "test7: roundtrip to cpp-output" $ do
      collectResults (runRoundtripCppBackend
        ["test7/pipeline-intermediates/test7.smodule.json"]
        ["test7/pipeline-intermediates/sys.annotations.smodule.json"]
        ["test7"]
        "test7/cpp-output"
        "")
        `shouldReturn` MatchOutput
    it "test14: roundtrip to cpp-output" $ do
      collectResults (runRoundtripCppBackend
        ["test14/pipeline-intermediates/test14.smodule.json"]
        ["test14/pipeline-intermediates/sys.annotations.smodule.json"]
        ["test14"]
        "test14/cpp-output"
        "")
        `shouldReturn` MatchOutput
    it "test17: roundtrip to cpp-output" $ do
      collectResults (runRoundtripCppBackend
        ["test17/pipeline-intermediates/test17.smodule.json"]
        ["test17/pipeline-intermediates/sys.annotations.smodule.json"]
        ["test17"]
        "test17/cpp-output"
        "")
        `shouldReturn` MatchOutput
    it "test20: roundtrip to cpp-output" $ do
      collectResults (runRoundtripCppBackend
        ["test20/pipeline-intermediates/test20.smodule.json"]
        ["test20/pipeline-intermediates/sys.annotations.smodule.json"]
        ["test20"]
        "test20/cpp-output"
        "")
        `shouldReturn` MatchOutput
    it "test29: roundtrip to cpp-output" $ do
      collectResults (runRoundtripCppBackend
        ["test29/pipeline-intermediates/test29.smodule.json"]
        ["test29/pipeline-intermediates/sys.annotations.smodule.json"]
        ["test29"]
        "test29/cpp-output"
        "")
        `shouldReturn` MatchOutput

  describe "roundtrip: smodule.json -> Java" $ do
    it "test3: roundtrip to java-output" $ do
      collectResults (runRoundtripJavaBackend
        ["test3/pipeline-intermediates/test3.smodule.json"]
        ["test3/pipeline-intermediates/sys.annotations.smodule.json"]
        ["test3"]
        "test3/java-output"
        id)
        `shouldReturn` MatchOutput
    it "test7: roundtrip to java-output" $ do
      collectResults (runRoundtripJavaBackend
        ["test7/pipeline-intermediates/test7.smodule.json"]
        ["test7/pipeline-intermediates/sys.annotations.smodule.json"]
        ["test7"]
        "test7/java-output"
        id)
        `shouldReturn` MatchOutput
    it "test14: roundtrip to java-output" $ do
      collectResults (runRoundtripJavaBackend
        ["test14/pipeline-intermediates/test14.smodule.json"]
        ["test14/pipeline-intermediates/sys.annotations.smodule.json"]
        ["test14"]
        "test14/java-output"
        id)
        `shouldReturn` MatchOutput
    it "test17: roundtrip to java-output" $ do
      collectResults (runRoundtripJavaBackend
        ["test17/pipeline-intermediates/test17.smodule.json"]
        ["test17/pipeline-intermediates/sys.annotations.smodule.json"]
        ["test17"]
        "test17/java-output"
        id)
        `shouldReturn` MatchOutput
    it "test20: roundtrip to java-output" $ do
      collectResults (runRoundtripJavaBackend
        ["test20/pipeline-intermediates/test20.smodule.json"]
        ["test20/pipeline-intermediates/sys.annotations.smodule.json"]
        ["test20"]
        "test20/java-output"
        id)
        `shouldReturn` MatchOutput
    it "test24: roundtrip to java-output" $ do
      collectResults (runRoundtripJavaBackend
        ["test24/pipeline-intermediates/test24.smodule.json"]
        ["test24/pipeline-intermediates/sys.annotations.smodule.json"]
        ["test24"]
        "test24/java-output"
        id)
        `shouldReturn` MatchOutput
    it "test29: roundtrip to java-output" $ do
      collectResults (runRoundtripJavaBackend
        ["test29/pipeline-intermediates/test29.smodule.json"]
        ["test29/pipeline-intermediates/sys.annotations.smodule.json"]
        ["test29"]
        "test29/java-output"
        id)
        `shouldReturn` MatchOutput

  describe "roundtrip: smodule.json -> TypeScript" $ do
    it "test3: roundtrip to ts-output" $ do
      collectResults (runRoundtripTsBackend id
        ["test3/pipeline-intermediates/test3.smodule.json"]
        ["test3/pipeline-intermediates/sys.annotations.smodule.json"]
        ["test3"]
        "test3/ts-output")
        `shouldReturn` MatchOutput
    it "test7: roundtrip to ts-output" $ do
      collectResults (runRoundtripTsBackend id
        ["test7/pipeline-intermediates/test7.smodule.json"]
        ["test7/pipeline-intermediates/sys.annotations.smodule.json"]
        ["test7"]
        "test7/ts-output")
        `shouldReturn` MatchOutput
    it "test23: roundtrip to ts-output" $ do
      collectResults (runRoundtripTsBackend id
        ["test23/pipeline-intermediates/test23.smodule.json"]
        ["test23/pipeline-intermediates/sys.annotations.smodule.json", "test23/pipeline-intermediates/adlc.config.typescript.smodule.json"]
        ["test23"]
        "test23/ts-output")
        `shouldReturn` MatchOutput
    it "test24: roundtrip to ts-output" $ do
      collectResults (runRoundtripTsBackend id
        ["test24/pipeline-intermediates/test24.smodule.json"]
        ["test24/pipeline-intermediates/sys.annotations.smodule.json"]
        ["test24"]
        "test24/ts-output")
        `shouldReturn` MatchOutput
    it "test29: roundtrip to ts-output" $ do
      collectResults (runRoundtripTsBackend (\tf -> tf{TS.tsExcludedAstAnnotations=Just []})
        ["test29/pipeline-intermediates/test29.smodule.json"]
        ["test29/pipeline-intermediates/sys.annotations.smodule.json"]
        ["test29"]
        "test29/ts-output")
        `shouldReturn` MatchOutput

  describe "roundtrip: smodule.json -> Rust" $ do
    it "test1: roundtrip to rs-output" $ do
      collectResults (runRoundtripRsBackend
        ["test1/pipeline-intermediates/test1.smodule.json"]
        ["test1/pipeline-intermediates/sys.annotations.smodule.json"]
        ["test1"]
        "test1/rs-output"
        "test1::adl")
        `shouldReturn` MatchOutput
    it "test3: roundtrip to rs-output" $ do
      collectResults (runRoundtripRsBackend
        ["test3/pipeline-intermediates/test3.smodule.json"]
        ["test3/pipeline-intermediates/sys.annotations.smodule.json"]
        ["test3"]
        "test3/rs-output"
        "test3::adl")
        `shouldReturn` MatchOutput
    it "test7: roundtrip to rs-output" $ do
      collectResults (runRoundtripRsBackend
        ["test7/pipeline-intermediates/test7.smodule.json"]
        ["test7/pipeline-intermediates/sys.annotations.smodule.json"]
        ["test7"]
        "test7/rs-output"
        "test7::adl")
        `shouldReturn` MatchOutput
    it "test14: roundtrip to rs-output" $ do
      collectResults (runRoundtripRsBackend
        ["test14/pipeline-intermediates/test14.smodule.json"]
        ["test14/pipeline-intermediates/sys.annotations.smodule.json"]
        ["test14"]
        "test14/rs-output"
        "test14::adl")
        `shouldReturn` MatchOutput
    it "test20: roundtrip to rs-output" $ do
      collectResults (runRoundtripRsBackend
        ["test20/pipeline-intermediates/test20.smodule.json"]
        ["test20/pipeline-intermediates/sys.annotations.smodule.json"]
        ["test20"]
        "test20/rs-output"
        "test20::adl")
        `shouldReturn` MatchOutput
    it "test29: roundtrip to rs-output" $ do
      collectResults (runRoundtripRsBackend
        ["test29/pipeline-intermediates/test29.smodule.json"]
        ["test29/pipeline-intermediates/sys.annotations.smodule.json"]
        ["test29"]
        "test29/rs-output"
        "test29::adl")
        `shouldReturn` MatchOutput

  describe "adlc cpp backend" $ do
    it "generates expected code for an empty module" $ do
      collectResults (runCppBackend1 "test1")
        `shouldReturn` MatchOutput
    it "generates expected code for various structures" $ do
      collectResults (runCppBackend1 "test2")
        `shouldReturn` MatchOutput
    it "generates expected code for structures with default overrides" $ do
      collectResults (runCppBackend1 "test3")
        `shouldReturn` MatchOutput
    it "generates expected code for custom type mappings" $ do
      collectResults (runCppBackend ["test4/input",stdsrc] ["test4"] "test4/cpp-output" "")
        `shouldReturn` MatchOutput
    it "generates expected code for various unions" $ do
      collectResults (runCppBackend1 "test5")
        `shouldReturn` MatchOutput
    it "generates expected code for nullable" $ do
      collectResults (runCppBackend1 "test6")
        `shouldReturn` MatchOutput
    it "generates expected code for the standard library" $ do
      collectResults (runCppBackend [stdsrc] stdModules "test6/cpp-output-std" "")
        `shouldReturn` MatchOutput
    it "generates expected code type aliases and newtypes" $ do
      collectResults (runCppBackend1 "test7")
        `shouldReturn` MatchOutput
    it "generates valid names when ADL contains C++ reserved words" $ do
      collectResults (runCppBackend1 "test14")
        `shouldReturn` MatchOutput
    it "generates/references include files with a custom prefix" $ do
      collectResults (runCppBackend ["test16/input",stdsrc] ["test"] "test16/cpp-output" "adl")
        `shouldReturn` MatchOutput
    it "Expands typedefs in code generation when necessary" $ do
      collectResults (runCppBackend1 "test17")
        `shouldReturn` MatchOutput
    it "Generates code correctly for mutually recursive types" $ do
      collectResults (runCppBackend1 "test18")
        `shouldReturn` MatchOutput
    it "Correctly uses specified serialisation field names" $ do
      collectResults (runCppBackend1 "test20")
        `shouldReturn` MatchOutput
    it "Generates the correct code for the picture demo" $ do
      collectResults (runCppBackend ["demo1/input",stdsrc] ["picture"] "demo1/cpp-output" "")
        `shouldReturn` MatchOutput
    it "generates correct keys for stringmap literals" $ do
      collectResults (runCppBackend1 "test29")
        `shouldReturn` MatchOutput

  describe "adlc java backend" $ do
    it "generates expected code for various structures" $ do
      collectResults (runJavaBackend1 "test2")
        `shouldReturn` MatchOutput
    it "generates expected code for structures with default overrides" $ do
      collectResults (runJavaBackend1 "test3")
        `shouldReturn` MatchOutput
    it "generates expected code for custom type mappings" $ do
      collectResults (runJavaBackend
          ["test4/input",stdsrc] ["test4/input/test4.adl"]
          "test4/java-output"
          (withJavaOutputPackage "org.adl")
          )
        `shouldReturn` MatchOutput
    it "generates expected code for various unions" $ do
      collectResults (runJavaBackend1 "test5")
        `shouldReturn` MatchOutput
    it "generates expected code for type aliases and newtypes" $ do
      collectResults (runJavaBackend1 "test7")
        `shouldReturn` MatchOutput
    it "generates expected code for the core standard library" $ do
      let modules = ["test6"] <> stdModules
      collectResults (runJavaBackend ["test6/input", stdsrc] modules "test6/java-output"
                      (withJavaOutputPackage "org.adl"))
        `shouldReturn` MatchOutput
    it "generates valid names when ADL contains java reserved words" $ do
      collectResults (runJavaBackend1 "test14")
        `shouldReturn` MatchOutput
    it "generates/references include files with a custom prefix" $ do
      collectResults (runJavaBackend ["test16/input",stdsrc] ["test","test2"] "test16/java-output" id)
        `shouldReturn` MatchOutput
    it "Expands typedefs in code generation" $ do
      collectResults (runJavaBackend1 "test17")
        `shouldReturn` MatchOutput
    it "Correctly uses specified serialisation field names" $ do
      collectResults (runJavaBackend1 "test20")
        `shouldReturn` MatchOutput
    it "generates to packages controlled by annotations" $ do
      collectResults (runJavaBackend
          ["test22/input",stdsrc] ["test22a","test22b"]
          "test22/java-output"
          (withJavaOutputPackage "org.adl")
          )
        `shouldReturn` MatchOutput
    it "generated code for type token primitives" $ do
      collectResults (runJavaBackend1 "test24")
        `shouldReturn` MatchOutput
    it "generated code for type aliases accross modules" $ do
      collectResults (runJavaBackend ["test25/input",stdsrc] ["admin"] "test25/java-output" id)
        `shouldReturn` MatchOutput
    it "generated code for SerializedWithInternalTag union annotation" $ do
      collectResults (runJavaBackend1 "test26")
        `shouldReturn` MatchOutput
    it "generated code for types that reference another type of the same name" $ do
      collectResults (runJavaBackend1 "test27")
        `shouldReturn` MatchOutput
    it "Generates the correct code for the picture demo" $ do
      collectResults (runJavaBackend ["demo1/input",stdsrc] ["picture"] "demo1/java-output" id)
        `shouldReturn` MatchOutput
    it "generates correct keys for stringmap literals" $ do
      collectResults (runJavaBackend1 "test29")
        `shouldReturn` MatchOutput
    it "doesn't intefer with template parameters in literal strings" $ do
      collectResults (runJavaBackend1 "test30")
        `shouldReturn` MatchOutput

  describe "adlc javascript backend" $ do
    it "generates expected code for the standard library" $ do
      collectResults (runJsBackend [stdsrc] stdModules "test6/js-output")
        `shouldReturn` MatchOutput
    it "generates expected output for custom annotation types" $ do
      collectResults (runJsBackend [stdsrc, "test21/input"] ["test"] "test21/js-output")
        `shouldReturn` MatchOutput

  describe "adlc typescript backend" $ do
    it "generates expected output for various structures" $
      collectResults (runTsBackend id [stdsrc, "test2/input"] ["test2"] "test2/ts-output")
        `shouldReturn` MatchOutput
    it "generates expected code for structures with default overrides" $ do
      collectResults (runTsBackend id [stdsrc, "test3/input"] ["test3"] "test3/ts-output")
        `shouldReturn` MatchOutput
    it "generates expected code for various unions" $ do
      collectResults (runTsBackend id [stdsrc, "test5/input"] ["test5"] "test5/ts-output")
        `shouldReturn` MatchOutput
    it "generates expected code for the standard library" $ do
      let srcs = stdModules <> ["test6"]
      collectResults (runTsBackend id [stdsrc, "test6/input"] srcs "test6/ts-output")
          `shouldReturn` MatchOutput
    it "generates expected code for type aliases and newtypes" $ do
      collectResults (runTsBackend id [stdsrc, "test7/input"] ["test7"] "test7/ts-output")
        `shouldReturn` MatchOutput
    it "Generates the correct code for the picture demo" $ do
      collectResults (runTsBackend id [stdsrc, "demo1/input"] ["picture"] "demo1/ts-output")
        `shouldReturn` MatchOutput
    it "Handles annotations and docstrings correctly" $ do
      collectResults (runTsBackend id [stdsrc, "test23/input"] ["test23"] "test23/ts-output")
        `shouldReturn` MatchOutput
    it "generates code for type token primitives" $ do
      collectResults (runTsBackend id [stdsrc, "test24/input"] ["test24"] "test24/ts-output")
        `shouldReturn` MatchOutput
    it "generates correct keys for stringmap literals" $ do
      collectResults (runTsBackend (\tf -> tf{TS.tsExcludedAstAnnotations=Just []}) [stdsrc, "test29/input"] ["test29"] "test29/ts-output")
        `shouldReturn` MatchOutput

  describe "adlc rust backend" $ do
    it "generates expected code for an empty module" $ do
      collectResults (runRsBackend [stdsrc, "test1/input"] ["test1"] "test1/rs-output" "test1::adl")
        `shouldReturn` MatchOutput
    it "generates expected output for various structures" $
      collectResults (runRsBackend [stdsrc, "test2/input"] ["test2"] "test2/rs-output" "test2::adl")
        `shouldReturn` MatchOutput
    it "generates expected code for structures with default overrides" $ do
      collectResults (runRsBackend [stdsrc, "test3/input"] ["test3"] "test3/rs-output" "test3::adl")
        `shouldReturn` MatchOutput
    it "generates expected code for custom type mappings" $ do
      collectResults (runRsBackend [stdsrc, "test4/input"] ["test4", "sys.types"] "test4/rs-output" "test4::adl")
        `shouldReturn` MatchOutput
    it "generates expected code for various unions" $ do
      collectResults (runRsBackend [stdsrc, "test5/input"] ["test5"] "test5/rs-output" "test5::adl")
        `shouldReturn` MatchOutput
    it "generates expected code for type aliases and newtypes" $ do
      collectResults (runRsBackend [stdsrc, "test7/input"] ["test7"] "test7/rs-output" "test7::adl")
        `shouldReturn` MatchOutput
    it "Generates code correctly for mutually recursive types" $ do
      collectResults (runRsBackend [stdsrc, "test18/input"] ["test18"] "test18/rs-output" "test18::adl")
        `shouldReturn` MatchOutput
    it "generates valid names when ADL contains rust reserved words" $ do
      collectResults (runRsBackend [stdsrc, "test14/input"] ["test14"] "test14/rs-output" "test14::adl")
        `shouldReturn` MatchOutput
    it "Correctly uses specified serialisation field names" $ do
      collectResults (runRsBackend [stdsrc,"test20/input"] ["test20"] "test20/rs-output" "test20::adl")
        `shouldReturn` MatchOutput
    it "Generates the correct code for the picture demo" $ do
      collectResults (runRsBackend [stdsrc,"demo1/input"] ["picture"] "demo1/rs-output" "demo1::adl")
        `shouldReturn` MatchOutput
    it "generates expected code for the standard library" $ do
      let modules = stdModules <> ["test6"]
      collectResults (runRsBackend [stdsrc, "test6/input"] modules "test6/rs-output" "test6::adl")
          `shouldReturn` MatchOutput
    it "generates correct keys for stringmap literals" $ do
      collectResults (runRsBackend [stdsrc,"test29/input"] ["test29"] "test29/rs-output" "test29::adl")
        `shouldReturn` MatchOutput

  where
    collectResults1 resultvar test = do
      r <- test
      atomically $ do
        modifyTVar' resultvar (r:)
      return r

    printRsyncCommands resultvar  = do
      results <- atomically $ readTVar resultvar
      putStrLn "\n** Rsync commands to update"
      mapM_ printRsyncCommand results

    printRsyncCommand (OutputDiff expected actual _) = putStrLn ("rsync -r --delete " <> actual <> "/ " <> expected <> "/")
    printRsyncCommand _ = return ()

main :: IO ()
main = do
  setCurrentDirectory "tests"
  runTests
