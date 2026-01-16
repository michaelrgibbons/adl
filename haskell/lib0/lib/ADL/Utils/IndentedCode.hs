{-# LANGUAGE OverloadedStrings #-}

-- | A trivial DSL for generated indented block structured text
module ADL.Utils.IndentedCode where

import qualified Data.Char as C
import qualified Data.Text as T
import qualified Data.List as L
import qualified Data.Aeson as JSON
import qualified Data.Vector as V

import qualified Data.Semigroup as S
import Data.Monoid

import ADL.Utils.Format

data Code = CEmpty
          | CLine T.Text
          | CSpan Code Code
          | CAppend Code Code
          | CIndent Code
          deriving (Show)

-- | ToJSON instance for Code
-- Matches the Rust serde format with #[serde(tag = "tag", content = "content")]
-- 
-- Examples:
--   CEmpty         -> {"tag": "Empty"}
--   CLine "x"      -> {"tag": "Line", "content": "x"}
--   CIndent c      -> {"tag": "Indent", "content": <c>}
--   CAppend c1 c2  -> {"tag": "Append", "content": [<c1>, <c2>]}
--   CSpan c1 c2    -> {"tag": "Span", "content": [<c1>, <c2>]}
instance JSON.ToJSON Code where
  toJSON CEmpty = JSON.object ["tag" JSON..= ("Empty" :: T.Text)]
  toJSON (CLine t) = JSON.object 
    [ "tag" JSON..= ("Line" :: T.Text)
    , "content" JSON..= t 
    ]
  toJSON (CIndent c) = JSON.object 
    [ "tag" JSON..= ("Indent" :: T.Text)
    , "content" JSON..= c 
    ]
  toJSON (CAppend c1 c2) = JSON.object 
    [ "tag" JSON..= ("Append" :: T.Text)
    , "content" JSON..= JSON.Array (V.fromList [JSON.toJSON c1, JSON.toJSON c2])
    ]
  toJSON (CSpan c1 c2) = JSON.object 
    [ "tag" JSON..= ("Span" :: T.Text)
    , "content" JSON..= JSON.Array (V.fromList [JSON.toJSON c1, JSON.toJSON c2])
    ]

-- | FromJSON instance for Code (for roundtrip testing)
instance JSON.FromJSON Code where
  parseJSON = JSON.withObject "Code" $ \o -> do
    tag <- o JSON..: "tag"
    case tag :: T.Text of
      "Empty" -> return CEmpty
      "Line" -> CLine <$> o JSON..: "content"
      "Indent" -> CIndent <$> o JSON..: "content"
      "Append" -> do
        arr <- o JSON..: "content"
        case arr of
          JSON.Array v | V.length v == 2 -> do
            c1 <- JSON.parseJSON (v V.! 0)
            c2 <- JSON.parseJSON (v V.! 1)
            return $ CAppend c1 c2
          _ -> fail "Append content must be an array of 2 Code values"
      "Span" -> do
        arr <- o JSON..: "content"
        case arr of
          JSON.Array v | V.length v == 2 -> do
            c1 <- JSON.parseJSON (v V.! 0)
            c2 <- JSON.parseJSON (v V.! 1)
            return $ CSpan c1 c2
          _ -> fail "Span content must be an array of 2 Code values"
      _ -> fail $ "Unknown Code tag: " ++ T.unpack tag

instance S.Semigroup Code where
  (<>) = CAppend

instance Monoid Code where
  mempty = CEmpty
  mappend = (S.<>) -- redundant from ghc 8.4

cline :: T.Text -> Code
cline t = CLine t

cspan :: Code -> Code -> Code
cspan c1 c2 = CSpan c1 c2

clineN :: [T.Text] -> Code
clineN ts = mconcat (map CLine ts)

indent :: Code -> Code
indent = CIndent

indentN :: [Code] -> Code
indentN = CIndent . mconcat

cblock :: T.Text -> Code -> Code
cblock "" body = cline "{"  <> indent body <> cline "}"
cblock intro body =  cline (intro <> " {")  <> indent body <> cline "}"

cblock1 :: T.Text -> Code -> Code
cblock1 intro body =
  cline (intro <> " {")  <> indent body <> cline "};"

coverride :: T.Text -> Code -> Code
coverride intro body =
  cline "@Override" <> cline (intro <> " {")  <> indent body <> cline "}"

ctemplate :: T.Text -> [T.Text] -> Code
ctemplate pattern params = cline $ template pattern params

codeText :: Maybe Int -> Code -> [T.Text]
codeText maxLineLength c = mkLines "" c
  where
    mkLines i CEmpty = []
    mkLines i (CAppend c1 c2) = mkLines i c1 <> mkLines i c2
    mkLines i (CSpan c1 c2) = joinSpannedText i (mkLines i c1) (mkLines i c2)
    mkLines i (CIndent c) = mkLines (indentStr <> i) c
    mkLines i (CLine "") = [""]
    mkLines i (CLine t) = case breakLine ((-) <$> maxLineLength <*> (pure (T.length i))) t of
      [] -> []
      (l1:ls) -> (i <> l1):[i <> i <> l | l <- ls]
    indentStr = "  "

joinSpannedText :: T.Text -> [T.Text] -> [T.Text] -> [T.Text]
joinSpannedText _ [] [] = []
joinSpannedText _ list1 [] = list1
joinSpannedText _ [] list2 = list2
joinSpannedText prefix list1 (l2head:l2tail) =
  L.init list1 <>  [joinedLine] <> l2tail
  where
    joinedLine = L.last list1 <> lines2HeadUnindented
    (_, lines2HeadUnindented) = T.splitAt (T.length prefix) l2head

breakLine :: Maybe Int -> T.Text -> [T.Text]
breakLine Nothing t = [t]
breakLine (Just maxlength) t
  | T.length t < maxlength = [t]
  | otherwise = map (T.strip . T.concat) (assemble 0 [] (lineBreakChunks t))
  where
    assemble len cline [] = [cline]
    assemble len cline (c:cs)
      | len + T.length c > maxlength = case cline of
           [] -> assemble (T.length c) [c] cs
           _ -> cline : assemble (T.length c) [c] cs
      | otherwise = assemble (len + T.length c) (cline++[c]) cs


lineBreakChunks :: T.Text -> [T.Text]
lineBreakChunks t = map (T.pack . reverse) (chunks "" (T.unpack t))
  where
    -- We break after ',' '=', or '(', but never within
    -- strings
    chunks cs [] = [cs]
    chunks cs ('\'':s) = quote1 ('\'':cs) s
    chunks cs ('\"':s) = quote2 ('\"':cs) s
    chunks cs (',':s) = (',':cs) : chunks "" s
    chunks cs ('=':s) = ('=':cs) : chunks "" s
    chunks cs ('(':s) = ('(':cs) : chunks "" s
    chunks cs (c:s) =  chunks (c:cs) s

    quote1 cs [] = [cs]
    quote1 cs ('\'':s) = chunks ('\'':cs) s
    quote1 cs ('\\':'\'':s) = quote1 ('\\':'\'':cs) s
    quote1 cs (c:s) =  quote1 (c:cs) s

    quote2 cs [] = [cs]
    quote2 cs ('\"':s) = chunks ('\"':cs) s
    quote2 cs ('\\':'\"':s) = quote2 ('\\':'\"':cs) s
    quote2 cs (c:s) =  quote2 (c:cs) s

-- | Add appropriate  terminators to each of the text values in the
-- given list
addTerminators :: T.Text -> T.Text -> T.Text -> [T.Text] -> [T.Text]
addTerminators first other last ts = map (\(term,t) -> t<>term) (edgeCases first other last ts)

-- | Assign first,other,last values to items in a list
edgeCases :: a -> a -> a -> [b] -> [(a,b)]
edgeCases first other last bs = add0 bs
  where
    add0 (b1:b2:bs) =  (first,b1):add1 (b2:bs)
    add0 bs = add1 bs
    add1 [b] = [(last,b)]
    add1 (b:bs) = ((other,b)):add1 bs
    add1 [] = []

capitalise :: T.Text -> T.Text
capitalise text = T.cons (C.toUpper (T.head text)) (T.tail text)

doubleQuote :: T.Text -> T.Text
doubleQuote s = "\"" <> T.replace "\"" "\\\"" s <> "\""

