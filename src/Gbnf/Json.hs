-- | Just enough JSON to read schemas.
module Gbnf.Json
  ( Value (..)
  , parseJson
  , encode
  , lookupKey
  ) where

import Data.Char (chr, isHexDigit)
import Data.List (intercalate)
import Numeric (readHex, showHex)
import Text.Parsec
import Text.Parsec.String (Parser)

data Value
  = Null
  | Bool Bool
  | Number String
  -- ^ kept as written, so 1.50 stays 1.50
  | String String
  | Array [Value]
  | Object [(String, Value)]
  -- ^ in the order written
  deriving (Eq, Show)

lookupKey :: String -> Value -> Maybe Value
lookupKey k (Object kvs) = lookup k kvs
lookupKey _ _ = Nothing

parseJson :: FilePath -> String -> Either String Value
parseJson file source = case parse (spaces *> value <* spaces <* eof) file source of
  Left e -> Left (show e)
  Right v -> Right v

value :: Parser Value
value =
  choice
    [ Null <$ string "null"
    , Bool True <$ string "true"
    , Bool False <$ string "false"
    , Number <$> number
    , String <$> stringLit
    , Array <$> between (char '[' >> spaces) (char ']') (sepBy (value <* spaces) (char ',' >> spaces))
    , Object <$> between (char '{' >> spaces) (char '}') (sepBy pair (char ',' >> spaces))
    ]
    <?> "a JSON value"
  where
    pair = do
      k <- stringLit
      spaces >> char ':' >> spaces
      v <- value
      spaces
      return (k, v)

number :: Parser String
number = do
  sign <- option "" (string "-")
  whole <- string "0" <|> ((:) <$> oneOf "123456789" <*> many digit)
  frac <- option "" ((:) <$> char '.' <*> many1 digit)
  ex <- option "" $ do
    e <- oneOf "eE"
    s <- option "" (string "+" <|> string "-")
    ds <- many1 digit
    return (e : s ++ ds)
  return (sign ++ whole ++ frac ++ ex)

stringLit :: Parser String
stringLit = char '"' *> many piece <* char '"'
  where
    piece = (char '\\' >> escaped) <|> satisfy (\c -> c /= '"' && c /= '\\' && c >= ' ')
    escaped =
      choice
        [ '"' <$ char '"'
        , '\\' <$ char '\\'
        , '/' <$ char '/'
        , '\b' <$ char 'b'
        , '\f' <$ char 'f'
        , '\n' <$ char 'n'
        , '\r' <$ char 'r'
        , '\t' <$ char 't'
        , char 'u' >> unicode
        ]
    unicode = do
      hi <- hex4
      if hi >= 0xD800 && hi < 0xDC00
        then do
          _ <- string "\\u"
          lo <- hex4
          return (chr (0x10000 + (hi - 0xD800) * 0x400 + (lo - 0xDC00)))
        else return (chr hi)
    hex4 = fst . head . readHex <$> count 4 (satisfy isHexDigit)

-- | Compact JSON, as a model would write a value.
encode :: Value -> String
encode v = case v of
  Null -> "null"
  Bool b -> if b then "true" else "false"
  Number n -> n
  String s -> encodeString s
  Array xs -> "[" ++ intercalate "," (map encode xs) ++ "]"
  Object kvs -> "{" ++ intercalate "," [encodeString k ++ ":" ++ encode x | (k, x) <- kvs] ++ "}"

encodeString :: String -> String
encodeString s = "\"" ++ concatMap esc s ++ "\""
  where
    esc '"' = "\\\""
    esc '\\' = "\\\\"
    esc '\n' = "\\n"
    esc '\r' = "\\r"
    esc '\t' = "\\t"
    esc c
      | c < ' ' = "\\u" ++ pad (showHex (fromEnum c) "")
      | otherwise = [c]
    pad h = replicate (4 - length h) '0' ++ h
