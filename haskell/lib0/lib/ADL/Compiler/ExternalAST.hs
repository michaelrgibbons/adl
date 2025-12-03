{-# LANGUAGE OverloadedStrings #-}
module ADL.Compiler.ExternalAST(
  moduleNameToA2,
  moduleToA2,
  declToA2,
  -- Pipeline intermediate JSON exports (internal field names)
  module0ToJson,
  smoduleToJson,
  rmoduleToJson,
  loadCtxDebugToJson,
  moduleResolutionInfoToJson,
  -- Pipeline intermediate JSON parsing (for roundtrip testing)
  smoduleFromJson,
  module0FromJson,
  ) where

import qualified Data.Map as Map
import qualified Data.Text as T
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Aeson as JSON
import qualified Data.Aeson.Types as JSON
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Aeson.Key as AKey
import qualified Data.Vector as V
import qualified Data.HashMap.Strict as HM
import qualified Data.Scientific as S
import qualified ADL.Core.StringMap as SM

import Data.Text.Lazy.Builder

import Control.Monad
import Control.Monad.Trans

import ADL.Compiler.EIO
import ADL.Compiler.AST
import ADL.Compiler.Processing
import ADL.Compiler.Primitive
import ADL.Compiler.Utils

import ADL.Core.Value

import qualified ADL.Sys.Adlast as A2

-- | Convert the internal AST into an external one, suitable for serialisation.

moduleToA2 :: RModule -> A2.Module
moduleToA2 m = A2.Module name imports decls annotations
  where
    name = moduleNameToA2 (m_name m)
    imports = map importToA2 (m_imports m)
    decls = SM.StringMap (Map.map declToA2 (m_decls m))
    annotations = annotationsToA2 (m_annotations m)

importToA2 :: Import -> A2.Import
importToA2 (Import_Module mname) = A2.Import_moduleName (moduleNameToA2 mname)
importToA2 (Import_ScopedName sn) = A2.Import_scopedName (scopedNameToA2 sn)

moduleNameToA2 :: ModuleName -> A2.ModuleName
moduleNameToA2 mn = T.intercalate "." (unModuleName mn)

scopedNameToA2 :: ScopedName -> A2.ScopedName
scopedNameToA2 sn =A2.ScopedName (moduleNameToA2 (sn_moduleName sn))  (sn_name sn)

declToA2 :: RDecl -> A2.Decl
declToA2 d = A2.Decl (d_name d) (fmap fromIntegral (d_version d)) (declTypeToA2 (d_type d)) (annotationsToA2 (d_annotations d))

declTypeToA2 :: DeclType ResolvedType -> A2.DeclType
declTypeToA2 (Decl_Struct s) = A2.DeclType_struct_ (A2.Struct (s_typeParams s) (map fieldToA2 (s_fields s)))
declTypeToA2 (Decl_Union u) = A2.DeclType_union_ (A2.Union (u_typeParams u) (map fieldToA2 (u_fields u)))
declTypeToA2 (Decl_Typedef t) = A2.DeclType_type_ (A2.TypeDef (t_typeParams t) (typeExprToA2 (t_typeExpr t)))
declTypeToA2 (Decl_Newtype n) = A2.DeclType_newtype_ (A2.NewType (n_typeParams n) (typeExprToA2 (n_typeExpr n)) (n_default n))

fieldToA2 :: Field ResolvedType -> A2.Field
fieldToA2 f = A2.Field (f_name f) (f_serializedName f) (typeExprToA2 (f_type f)) (f_default f) (annotationsToA2 (f_annotations f))

typeExprToA2 :: TypeExpr ResolvedType -> A2.TypeExpr
typeExprToA2 (TypeExpr rt rts) = A2.TypeExpr (typeRefToA2 rt) (map typeExprToA2 rts)

typeRefToA2 :: ResolvedType -> A2.TypeRef
typeRefToA2 (RT_Named (sn,_)) = A2.TypeRef_reference (scopedNameToA2 sn)
typeRefToA2 (RT_Param i) = A2.TypeRef_typeParam i
typeRefToA2 (RT_Primitive p) = A2.TypeRef_primitive (ptToText p)

annotationsToA2 :: Map.Map ScopedName (ResolvedType,JSON.Value) -> Map.Map A2.ScopedName JSON.Value
annotationsToA2 = Map.fromList . map (\(k,(_,v)) -> (scopedNameToA2 k,v)) . Map.toList

-- ============================================================================
-- Pipeline Intermediate JSON Serialization
-- ============================================================================

-- | Convert LoadCtxDebug to JSON
loadCtxDebugToJson :: LoadCtxDebug -> JSON.Value
loadCtxDebugToJson lcd = JSON.object
  [ "searchPaths" JSON..= lcd_searchPaths lcd
  , "resolvedPaths" JSON..= lcd_resolvedPaths lcd
  , "mergeExtensions" JSON..= lcd_mergeExtensions lcd
  , "packages" JSON..= map packageDebugInfoToJson (lcd_packages lcd)
  , "moduleResolutions" JSON..= map moduleResolutionInfoToJson (lcd_moduleResolutions lcd)
  ]

-- | Convert PackageDebugInfo to JSON
packageDebugInfoToJson :: PackageDebugInfo -> JSON.Value
packageDebugInfoToJson pdi = JSON.object
  [ "path" JSON..= pdi_path pdi
  , "name" JSON..= pdi_name pdi
  , "dependencies" JSON..= map (\(t, p) -> JSON.object ["type" JSON..= t, "path" JSON..= p]) (pdi_dependencies pdi)
  ]

-- | Convert ModuleResolutionInfo to JSON
moduleResolutionInfoToJson :: ModuleResolutionInfo -> JSON.Value
moduleResolutionInfoToJson mri = JSON.object
  [ "moduleName" JSON..= moduleNameToA2 (mri_moduleName mri)
  , "candidatesChecked" JSON..= map (\(p, e) -> JSON.object ["path" JSON..= p, "exists" JSON..= e]) (mri_candidatesChecked mri)
  , "resolvedPath" JSON..= mri_resolvedPath mri
  , "mergeFiles" JSON..= mri_mergeFiles mri
  ]

-- | Convert Module0 Decl0 to JSON (pre-annotation merge)
-- Field names match Haskell AST.hs: Module0 { m0_name, m0_imports, m0_decls, m0_annotations }
module0ToJson :: Module0 Decl0 -> JSON.Value
module0ToJson m0 = JSON.object
  [ "m0_name" JSON..= moduleNameToA2 (m0_name m0)
  , "m0_imports" JSON..= map importToJson (m0_imports m0)
  , "m0_decls" JSON..= map decl0ToJson (m0_decls m0)
  , "m0_annotations" JSON..= annotationsScopedToJson (m0_annotations m0)
  ]

-- | Convert SModule to JSON (post-annotation merge, pre-resolution)
-- Field names match Haskell AST.hs: Module { m_name, m_imports, m_decls, m_declOrder, m_annotations }
smoduleToJson :: SModule -> JSON.Value
smoduleToJson m = JSON.object
  [ "m_name" JSON..= moduleNameToA2 (m_name m)
  , "m_imports" JSON..= map importToJson (m_imports m)
  , "m_decls" JSON..= JSON.object [(AKey.fromText name, sdeclToJson decl) | (name, decl) <- Map.toList (m_decls m)]
  , "m_declOrder" JSON..= m_declOrder m
  , "m_annotations" JSON..= annotationsScopedToJson (m_annotations m)
  ]

-- | Convert Import to JSON
-- Uses Haskell constructor names: Import_Module, Import_ScopedName
importToJson :: Import -> JSON.Value
importToJson (Import_Module mn) = JSON.object
  [ "Import_Module" JSON..= moduleNameToA2 mn ]
importToJson (Import_ScopedName sn) = JSON.object
  [ "Import_ScopedName" JSON..= scopedNameToJson sn ]

-- | Convert ScopedName to JSON
-- Field names match Haskell AST.hs: ScopedName { sn_moduleName, sn_name }
scopedNameToJson :: ScopedName -> JSON.Value
scopedNameToJson sn = JSON.object
  [ "sn_moduleName" JSON..= moduleNameToA2 (sn_moduleName sn)
  , "sn_name" JSON..= sn_name sn
  ]

-- | Convert Decl0 to JSON
-- Uses Haskell constructor names: Decl0_Decl, Decl0_Annotation
decl0ToJson :: Decl0 -> JSON.Value
decl0ToJson (Decl0_Decl decl) = JSON.object
  [ "Decl0_Decl" JSON..= sdeclToJson decl
  ]
decl0ToJson (Decl0_Annotation ann0) = JSON.object
  [ "Decl0_Annotation" JSON..= annotation0ToJson ann0
  ]

-- | Convert Annotation0 to JSON
-- Field names match Haskell AST.hs: Annotation0 { a0_target, a0_annotationName, a0_value }
annotation0ToJson :: Annotation0 -> JSON.Value
annotation0ToJson ann = JSON.object
  [ "a0_target" JSON..= annotation0TargetToJson (a0_target ann)
  , "a0_annotationName" JSON..= scopedNameToJson (a0_annotationName ann)
  , "a0_value" JSON..= a0_value ann
  ]

-- | Convert Annotation0Target to JSON
-- Uses Haskell constructor names: ATModule, ATDecl, ATField
annotation0TargetToJson :: Annotation0Target -> JSON.Value
annotation0TargetToJson ATModule = JSON.String "ATModule"
annotation0TargetToJson (ATDecl ident) = JSON.object [ "ATDecl" JSON..= ident ]
annotation0TargetToJson (ATField declName fieldName) = JSON.object
  [ "ATField" JSON..= JSON.object [ "decl" JSON..= declName, "field" JSON..= fieldName ] ]

-- | Convert SDecl (Decl () ScopedName) to JSON
-- Field names match Haskell AST.hs: Decl { d_name, d_version, d_annotations, d_type, d_customType }
sdeclToJson :: SDecl -> JSON.Value
sdeclToJson d = JSON.object
  [ "d_name" JSON..= d_name d
  , "d_version" JSON..= d_version d
  , "d_type" JSON..= sdeclTypeToJson (d_type d)
  , "d_annotations" JSON..= annotationsScopedToJson (d_annotations d)
  ]

-- | Convert DeclType ScopedName to JSON
-- Uses Haskell constructor names: Decl_Struct, Decl_Union, Decl_Typedef, Decl_Newtype
-- Field names match: Struct{s_typeParams, s_fields}, Union{u_typeParams, u_fields}, etc.
sdeclTypeToJson :: DeclType ScopedName -> JSON.Value
sdeclTypeToJson (Decl_Struct s) = JSON.object
  [ "Decl_Struct" JSON..= JSON.object
    [ "s_typeParams" JSON..= s_typeParams s
    , "s_fields" JSON..= map sfieldToJson (s_fields s)
    ]
  ]
sdeclTypeToJson (Decl_Union u) = JSON.object
  [ "Decl_Union" JSON..= JSON.object
    [ "u_typeParams" JSON..= u_typeParams u
    , "u_fields" JSON..= map sfieldToJson (u_fields u)
    ]
  ]
sdeclTypeToJson (Decl_Typedef t) = JSON.object
  [ "Decl_Typedef" JSON..= JSON.object
    [ "t_typeParams" JSON..= t_typeParams t
    , "t_typeExpr" JSON..= stypeExprToJson (t_typeExpr t)
    ]
  ]
sdeclTypeToJson (Decl_Newtype n) = JSON.object
  [ "Decl_Newtype" JSON..= JSON.object
    [ "n_typeParams" JSON..= n_typeParams n
    , "n_typeExpr" JSON..= stypeExprToJson (n_typeExpr n)
    , "n_default" JSON..= n_default n
    ]
  ]

-- | Convert Field ScopedName to JSON
-- Field names match Haskell AST.hs: Field { f_name, f_serializedName, f_type, f_default, f_annotations }
-- Note: f_default uses special handling:
--   - Nothing (no default) -> key is omitted entirely
--   - Just value -> "f_default": value
-- This distinguishes "no default" from "default is null"
sfieldToJson :: Field ScopedName -> JSON.Value
sfieldToJson f = JSON.object $ filter notNullPair
  [ "f_name" JSON..= f_name f
  , "f_serializedName" JSON..= f_serializedName f
  , "f_type" JSON..= stypeExprToJson (f_type f)
  , "f_annotations" JSON..= annotationsScopedToJson (f_annotations f)
  ] ++ maybeDefault
  where
    maybeDefault = case f_default f of
      Nothing -> []  -- Omit key entirely when no default
      Just v -> ["f_default" JSON..= v]  -- Include key with value when default exists
    notNullPair _ = True  -- Keep all pairs (filtering handled by maybeDefault)

-- | Convert TypeExpr ScopedName to JSON
stypeExprToJson :: TypeExpr ScopedName -> JSON.Value
stypeExprToJson (TypeExpr sn params) = JSON.object
  [ "typeRef" JSON..= scopedNameToJson sn
  , "parameters" JSON..= map stypeExprToJson params
  ]

-- | Convert Annotations ScopedName to JSON
annotationsScopedToJson :: Map.Map ScopedName (ScopedName, JSON.Value) -> JSON.Value
annotationsScopedToJson anns = JSON.Array $ V.fromList
  [ JSON.object
    [ "key" JSON..= scopedNameToJson k
    , "value" JSON..= v
    ]
  | (k, (_, v)) <- Map.toList anns
  ]

-- ============================================================================
-- RModule (Resolved) JSON Serialization with internal field names
-- ============================================================================

-- | Convert RModule to JSON with internal field names
-- Field names match Haskell AST.hs: Module { m_name, m_imports, m_decls, m_declOrder, m_annotations }
rmoduleToJson :: RModule -> JSON.Value
rmoduleToJson m = JSON.object
  [ "m_name" JSON..= moduleNameToA2 (m_name m)
  , "m_imports" JSON..= map importToJson (m_imports m)
  , "m_decls" JSON..= JSON.object [(AKey.fromText name, rdeclToJson decl) | (name, decl) <- Map.toList (m_decls m)]
  , "m_declOrder" JSON..= m_declOrder m
  , "m_annotations" JSON..= annotationsResolvedToJson (m_annotations m)
  ]

-- | Convert RDecl (Decl () ResolvedType) to JSON
-- Field names match Haskell AST.hs: Decl { d_name, d_version, d_annotations, d_type, d_customType }
rdeclToJson :: RDecl -> JSON.Value
rdeclToJson d = JSON.object
  [ "d_name" JSON..= d_name d
  , "d_version" JSON..= d_version d
  , "d_type" JSON..= rdeclTypeToJson (d_type d)
  , "d_annotations" JSON..= annotationsResolvedToJson (d_annotations d)
  ]

-- | Convert DeclType ResolvedType to JSON
-- Uses Haskell constructor names: Decl_Struct, Decl_Union, Decl_Typedef, Decl_Newtype
rdeclTypeToJson :: DeclType ResolvedType -> JSON.Value
rdeclTypeToJson (Decl_Struct s) = JSON.object
  [ "Decl_Struct" JSON..= JSON.object
    [ "s_typeParams" JSON..= s_typeParams s
    , "s_fields" JSON..= map rfieldToJson (s_fields s)
    ]
  ]
rdeclTypeToJson (Decl_Union u) = JSON.object
  [ "Decl_Union" JSON..= JSON.object
    [ "u_typeParams" JSON..= u_typeParams u
    , "u_fields" JSON..= map rfieldToJson (u_fields u)
    ]
  ]
rdeclTypeToJson (Decl_Typedef t) = JSON.object
  [ "Decl_Typedef" JSON..= JSON.object
    [ "t_typeParams" JSON..= t_typeParams t
    , "t_typeExpr" JSON..= rtypeExprToJson (t_typeExpr t)
    ]
  ]
rdeclTypeToJson (Decl_Newtype n) = JSON.object
  [ "Decl_Newtype" JSON..= JSON.object
    [ "n_typeParams" JSON..= n_typeParams n
    , "n_typeExpr" JSON..= rtypeExprToJson (n_typeExpr n)
    , "n_default" JSON..= n_default n
    ]
  ]

-- | Convert Field ResolvedType to JSON
-- Field names match Haskell AST.hs: Field { f_name, f_serializedName, f_type, f_default, f_annotations }
-- Note: f_default uses special handling (see sfieldToJson)
rfieldToJson :: Field ResolvedType -> JSON.Value
rfieldToJson f = JSON.object $
  [ "f_name" JSON..= f_name f
  , "f_serializedName" JSON..= f_serializedName f
  , "f_type" JSON..= rtypeExprToJson (f_type f)
  , "f_annotations" JSON..= annotationsResolvedToJson (f_annotations f)
  ] ++ maybeDefault
  where
    maybeDefault = case f_default f of
      Nothing -> []  -- Omit key entirely when no default
      Just v -> ["f_default" JSON..= v]  -- Include key with value when default exists

-- | Convert TypeExpr ResolvedType to JSON
-- TypeExpr is: data TypeExpr r = TypeExpr r [TypeExpr r]
rtypeExprToJson :: TypeExpr ResolvedType -> JSON.Value
rtypeExprToJson (TypeExpr rt params) = JSON.object
  [ "typeRef" JSON..= resolvedTypeToJson rt
  , "parameters" JSON..= map rtypeExprToJson params
  ]

-- | Convert ResolvedType to JSON
-- Uses Haskell constructor names: RT_Named, RT_Param, RT_Primitive
resolvedTypeToJson :: ResolvedType -> JSON.Value
resolvedTypeToJson (RT_Named (sn, _decl)) = JSON.object
  [ "RT_Named" JSON..= scopedNameToJson sn
  ]
resolvedTypeToJson (RT_Param ident) = JSON.object
  [ "RT_Param" JSON..= ident
  ]
resolvedTypeToJson (RT_Primitive pt) = JSON.object
  [ "RT_Primitive" JSON..= ptToText pt
  ]

-- | Convert Annotations ResolvedType to JSON
annotationsResolvedToJson :: Map.Map ScopedName (ResolvedType, JSON.Value) -> JSON.Value
annotationsResolvedToJson anns = JSON.Array $ V.fromList
  [ JSON.object
    [ "key" JSON..= scopedNameToJson k
    , "value" JSON..= v
    ]
  | (k, (_, v)) <- Map.toList anns
  ]

-- ============================================================================
-- JSON Parsing for Pipeline Intermediates (Roundtrip Testing)
-- ============================================================================

-- | Parse SModule from JSON
-- This allows loading serialized SModule for roundtrip compilation testing
smoduleFromJson :: JSON.Value -> Either String SModule
smoduleFromJson = JSON.parseEither parseSModule

-- | Parse ModuleName from dotted string
parseModuleNameFromText :: T.Text -> ModuleName
parseModuleNameFromText t
  | T.null t = ModuleName []
  | otherwise = ModuleName (T.splitOn "." t)

-- | Parse ScopedName from JSON
parseScopedName :: JSON.Value -> JSON.Parser ScopedName
parseScopedName = JSON.withObject "ScopedName" $ \o -> do
  mnText <- o JSON..: "sn_moduleName"
  name <- o JSON..: "sn_name"
  return $ ScopedName (parseModuleNameFromText mnText) name

-- | Parse Import from JSON
parseImport :: JSON.Value -> JSON.Parser Import
parseImport = JSON.withObject "Import" $ \o -> do
  case KM.lookup "Import_Module" o of
    Just mnVal -> do
      mnText <- JSON.parseJSON mnVal
      return $ Import_Module (parseModuleNameFromText mnText)
    Nothing -> case KM.lookup "Import_ScopedName" o of
      Just snVal -> Import_ScopedName <$> parseScopedName snVal
      Nothing -> fail "Import must have Import_Module or Import_ScopedName"

-- | Parse TypeExpr ScopedName from JSON
parseSTypeExpr :: JSON.Value -> JSON.Parser (TypeExpr ScopedName)
parseSTypeExpr = JSON.withObject "TypeExpr" $ \o -> do
  typeRef <- o JSON..: "typeRef" >>= parseScopedName
  params <- o JSON..: "parameters" >>= mapM parseSTypeExpr
  return $ TypeExpr typeRef params

-- | Parse Field ScopedName from JSON
parseSField :: JSON.Value -> JSON.Parser (Field ScopedName)
parseSField = JSON.withObject "Field" $ \o -> do
  name <- o JSON..: "f_name"
  serializedName <- o JSON..: "f_serializedName"
  typeExpr <- o JSON..: "f_type" >>= parseSTypeExpr
  -- Note: f_default can be:
  --   - Missing key: no default (Nothing)
  --   - null: default value is null (Just Null) - e.g. for Void types
  --   - other value: default value is that value (Just value)
  defVal <- case KM.lookup "f_default" o of
    Nothing -> return Nothing  -- Key not present
    Just JSON.Null -> return (Just JSON.Null)  -- Explicit null default
    Just v -> return (Just v)  -- Non-null default
  anns <- o JSON..: "f_annotations" >>= parseAnnotationsScopedName
  return $ Field name serializedName typeExpr defVal anns

-- | Parse DeclType ScopedName from JSON
parseSDeclType :: JSON.Value -> JSON.Parser (DeclType ScopedName)
parseSDeclType = JSON.withObject "DeclType" $ \o -> do
  case KM.lookup "Decl_Struct" o of
    Just sVal -> JSON.withObject "Struct" (\s -> do
      typeParams <- s JSON..: "s_typeParams"
      fields <- s JSON..: "s_fields" >>= mapM parseSField
      return $ Decl_Struct (Struct typeParams fields)) sVal
    Nothing -> case KM.lookup "Decl_Union" o of
      Just uVal -> JSON.withObject "Union" (\u -> do
        typeParams <- u JSON..: "u_typeParams"
        fields <- u JSON..: "u_fields" >>= mapM parseSField
        return $ Decl_Union (Union typeParams fields)) uVal
      Nothing -> case KM.lookup "Decl_Typedef" o of
        Just tVal -> JSON.withObject "Typedef" (\t -> do
          typeParams <- t JSON..: "t_typeParams"
          typeExpr <- t JSON..: "t_typeExpr" >>= parseSTypeExpr
          return $ Decl_Typedef (Typedef typeParams typeExpr)) tVal
        Nothing -> case KM.lookup "Decl_Newtype" o of
          Just nVal -> JSON.withObject "Newtype" (\n -> do
            typeParams <- n JSON..: "n_typeParams"
            typeExpr <- n JSON..: "n_typeExpr" >>= parseSTypeExpr
            defVal <- n JSON..:? "n_default"
            return $ Decl_Newtype (Newtype typeParams typeExpr defVal)) nVal
          Nothing -> fail "DeclType must be Decl_Struct, Decl_Union, Decl_Typedef, or Decl_Newtype"

-- | Parse SDecl from JSON
parseSDecl :: JSON.Value -> JSON.Parser SDecl
parseSDecl = JSON.withObject "Decl" $ \o -> do
  name <- o JSON..: "d_name"
  version <- o JSON..:? "d_version"
  declType <- o JSON..: "d_type" >>= parseSDeclType
  anns <- o JSON..: "d_annotations" >>= parseAnnotationsScopedName
  return $ Decl name version anns declType ()

-- | Parse Annotations with ScopedName keys from JSON
parseAnnotationsScopedName :: JSON.Value -> JSON.Parser (Annotations ScopedName)
parseAnnotationsScopedName = JSON.withArray "Annotations" $ \arr -> do
  pairs <- mapM parseAnnotationPair (V.toList arr)
  return $ Map.fromList pairs
  where
    parseAnnotationPair :: JSON.Value -> JSON.Parser (ScopedName, (ScopedName, JSON.Value))
    parseAnnotationPair = JSON.withObject "Annotation" $ \o -> do
      key <- o JSON..: "key" >>= parseScopedName
      value <- o JSON..: "value"
      return (key, (key, value))

-- | Parse SModule from JSON
parseSModule :: JSON.Value -> JSON.Parser SModule
parseSModule = JSON.withObject "SModule" $ \o -> do
  nameText <- o JSON..: "m_name"
  let name = parseModuleNameFromText nameText
  imports <- o JSON..: "m_imports" >>= mapM parseImport
  declsObj <- o JSON..: "m_decls"
  decls <- JSON.withObject "decls" parseDeclsMap declsObj
  declOrder <- o JSON..: "m_declOrder"
  anns <- o JSON..: "m_annotations" >>= parseAnnotationsScopedName
  return $ Module name imports decls declOrder anns
  where
    parseDeclsMap :: JSON.Object -> JSON.Parser (Map.Map Ident SDecl)
    parseDeclsMap obj = do
      pairs <- mapM parsePair (KM.toList obj)
      return $ Map.fromList pairs
    parsePair (k, v) = do
      decl <- parseSDecl v
      return (AKey.toText k, decl)

-- ============================================================================
-- Module0 JSON Parsing
-- ============================================================================

-- | Parse Module0 from JSON
module0FromJson :: JSON.Value -> Either String (Module0 Decl0)
module0FromJson = JSON.parseEither parseModule0Json

-- | Parse Module0 from JSON
parseModule0Json :: JSON.Value -> JSON.Parser (Module0 Decl0)
parseModule0Json = JSON.withObject "Module0" $ \o -> do
  nameText <- o JSON..: "m0_name"
  let name = parseModuleNameFromText nameText
  imports <- o JSON..: "m0_imports" >>= mapM parseImport
  decls <- o JSON..: "m0_decls" >>= mapM parseDecl0
  anns <- o JSON..: "m0_annotations" >>= parseAnnotationsScopedName
  return $ Module0 name imports decls anns

-- | Parse Decl0 from JSON (either Decl0_Decl or Decl0_Annotation)
parseDecl0 :: JSON.Value -> JSON.Parser Decl0
parseDecl0 = JSON.withObject "Decl0" $ \o -> do
  case KM.lookup "Decl0_Decl" o of
    Just declVal -> Decl0_Decl <$> parseSDecl declVal
    Nothing -> case KM.lookup "Decl0_Annotation" o of
      Just annVal -> Decl0_Annotation <$> parseAnnotation0 annVal
      Nothing -> fail "Decl0 must be Decl0_Decl or Decl0_Annotation"

-- | Parse Annotation0 from JSON
parseAnnotation0 :: JSON.Value -> JSON.Parser Annotation0
parseAnnotation0 = JSON.withObject "Annotation0" $ \o -> do
  target <- o JSON..: "a0_target" >>= parseAnnotation0Target
  annName <- o JSON..: "a0_annotationName" >>= parseScopedName
  value <- o JSON..: "a0_value"
  return $ Annotation0 target annName value

-- | Parse Annotation0Target from JSON
-- ATModule is serialized as a string "ATModule"
-- ATDecl is serialized as {"ATDecl": "declName"}
-- ATField is serialized as {"ATField": {"decl": "declName", "field": "fieldName"}}
parseAnnotation0Target :: JSON.Value -> JSON.Parser Annotation0Target
parseAnnotation0Target (JSON.String "ATModule") = return ATModule
parseAnnotation0Target (JSON.Object o) = do
  case KM.lookup "ATDecl" o of
    Just identVal -> ATDecl <$> JSON.parseJSON identVal
    Nothing -> case KM.lookup "ATField" o of
      Just fieldVal -> JSON.withObject "ATField" (\f -> do
        declIdent <- f JSON..: "decl"
        fieldIdent <- f JSON..: "field"
        return $ ATField declIdent fieldIdent) fieldVal
      Nothing -> fail "Annotation0Target object must have ATDecl or ATField key"
parseAnnotation0Target _ = fail "Annotation0Target must be \"ATModule\" string or object with ATDecl/ATField"
