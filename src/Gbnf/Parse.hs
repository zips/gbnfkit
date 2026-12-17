-- | Reading GBNF the way llama.cpp does, with errors that say where.
module Gbnf.Parse (parseGrammar) where

import Control.Monad (void, when)
import Data.Char (chr, isAsciiLower, isAsciiUpper, isDigit, isHexDigit)
import Data.List (intercalate)
import Gbnf.Syntax
import Numeric (readHex)
import Text.Parsec hiding (space, spaces)
import Text.Parsec.Error (Message (..), errorMessages)
import Text.Parsec.String (Parser)

-- | Parse a grammar. The error reads "file:line:column: error: message".
parseGrammar :: FilePath -> String -> Either String Grammar
parseGrammar file source = case parse grammar file source of
  Right g -> Right g
  Left e -> Left (showError e)

showError :: ParseError -> String
showError e = sourceName p ++ ":" ++ show (sourceLine p) ++ ":" ++ show (sourceColumn p) ++ ": error: " ++ message
  where
    p = errorPos e
    msgs = errorMessages e
    custom = [m | Message m <- msgs, not (null m)]
    unexpectedMsgs = [m | UnExpect m <- msgs, not (null m)] ++ [m | SysUnExpect m <- msgs, not (null m)]
    expected = dedupe [m | Expect m <- msgs, not (null m)]
    message
      | not (null custom) = head custom
      | otherwise =
          intercalate "; " $
            ["unexpected " ++ head unexpectedMsgs | not (null unexpectedMsgs)]
              ++ ["expected " ++ orList expected | not (null expected)]
    orList [x] = x
    orList xs = intercalate ", " (init xs) ++ " or " ++ last xs
    dedupe = foldr (\x acc -> if x `elem` acc then acc else x : acc) []

position :: Parser Pos
position = do
  p <- getPosition
  return (Pos (sourceLine p) (sourceColumn p))

-- Spaces and comments, without line breaks (rules end at a line break).
space :: Parser ()
space = skipMany ((void (oneOf " \t") <|> comment) <?> "")

-- Spaces, comments and line breaks.
spaceNl :: Parser ()
spaceNl = skipMany ((void (oneOf " \t\r\n") <|> comment) <?> "")

comment :: Parser ()
comment = char '#' >> skipMany (noneOf "\r\n")

grammar :: Parser Grammar
grammar = do
  spaceNl
  rules <- many (rule <* spaceNl)
  eof <?> "a rule name"
  return (Grammar rules)

-- llama.cpp allows letters, digits and dashes in names.
nameChar :: Parser Char
nameChar = satisfy (\c -> isAsciiLower c || isAsciiUpper c || isDigit c || c == '-')

name :: Parser String
name = do
  n <- many1 nameChar
  next <- lookAhead (optionMaybe anyChar)
  when (next == Just '_') (fail "rule names can have letters, digits and dashes, but not _")
  return n

rule :: Parser Rule
rule = do
  at <- position
  n <- name <?> "a rule name"
  space
  _ <- string "::=" <?> "\"::=\" after the rule name"
  spaceNl
  body <- alternatives False
  (void endOfLine <|> eof) <?> "the end of the rule (a new line)"
  return (Rule n at body)

-- In parentheses, line breaks are allowed anywhere.
alternatives :: Bool -> Parser Expr
alternatives nested = do
  first <- sequenceOf nested
  rest <- many ((char '|' <?> "\"|\"") >> spaceNl >> sequenceOf nested)
  return (if null rest then first else Alt (first : rest))

sequenceOf :: Bool -> Parser Expr
sequenceOf nested = do
  items <- many (item nested)
  return $ case items of
    [x] -> x
    xs -> Seq xs

item :: Bool -> Parser Expr
item nested = do
  at <- position
  a <- atom
  gap
  suffixes at a
  where
    gap = if nested then spaceNl else space
    suffixes at e =
      ( do
          e' <- repetition at e
          gap
          suffixes at e'
      )
        <|> return e

repetition :: Pos -> Expr -> Parser Expr
repetition at e =
  (char '*' >> return (Repeat at e 0 Nothing))
    <|> (char '+' >> return (Repeat at e 1 Nothing))
    <|> (char '?' >> return (Repeat at e 0 (Just 1)))
    <|> braces
  where
    braces = do
      _ <- char '{'
      spaceNl
      lo <- number <?> "a number of repetitions"
      spaceNl
      hi <-
        (char '}' >> return (Just lo))
          <|> ( do
                  _ <- char ','
                  spaceNl
                  hi <- optionMaybe number
                  spaceNl
                  _ <- char '}' <?> "\"}\""
                  return hi
              )
      case hi of
        Just h | h < lo -> fail ("{" ++ show lo ++ "," ++ show h ++ "}: the most repetitions is less than the least")
        _ -> return (Repeat at e lo hi)
    number = read <$> many1 digit

atom :: Parser Expr
atom = (literal <|> charClass <|> group <|> anyChar' <|> modelToken <|> reference) <?> "an item (\"text\", [class], (group), . or a rule name)"
  where
    group = do
      _ <- char '('
      spaceNl
      inner <- alternatives True
      _ <- char ')' <?> "\")\""
      -- Keep a group of one item as a group: llama.cpp makes a rule for it.
      return $ case inner of
        Alt _ -> inner
        Seq _ -> inner
        _ -> Seq [inner]
    anyChar' = char '.' >> return AnyChar
    -- <[1,5-9]> by id, or <think> by text (llama.cpp looks those up in the model).
    modelToken = do
      at <- position
      negated <- option False (True <$ char '!')
      _ <- char '<'
      inner <- byId <|> many1 (noneOf ">\r\n")
      _ <- char '>' <?> "\">\" to close the token"
      return (Token at negated inner)
    byId = do
      _ <- char '['
      ids <- many1 (digit <|> oneOf ",-")
      _ <- char ']' <?> "\"]\""
      return ("[" ++ ids ++ "]")
    reference = do
      at <- position
      Ref at <$> name

literal :: Parser Expr
literal = do
  _ <- char '"'
  cs <- many (((char '\\' >> escape) <|> noneOf "\"\\") <?> "")
  _ <- char '"' <?> "the closing quote"
  return (Lit cs)

charClass :: Parser Expr
charClass = do
  at <- position
  _ <- char '['
  negated <- option False (True <$ char '^')
  items <- many classItem
  _ <- char ']' <?> "\"]\""
  return (Class at negated items)
  where
    classItem = do
      a <- classChar
      option (Single a) (try (char '-' >> notFollowedBy (char ']') >> Range a <$> classChar))
    classChar = ((char '\\' >> escape) <|> noneOf "]\\") <?> ""

escape :: Parser Char
escape = do
  c <- anyChar
  case c of
    'x' -> hexChar 2
    'u' -> hexChar 4
    'U' -> hexChar 8
    't' -> return '\t'
    'r' -> return '\r'
    'n' -> return '\n'
    '\\' -> return '\\'
    '"' -> return '"'
    '[' -> return '['
    ']' -> return ']'
    '-' -> return '-'
    _ -> fail ("unknown escape \\" ++ [c] ++ "; llama.cpp understands \\n \\r \\t \\\\ \\\" \\[ \\] \\- \\xHH \\uHHHH \\UHHHHHHHH")
  where
    hexChar n = do
      ds <- count n (satisfy isHexDigit <?> "a hex digit")
      let v = fst (head (readHex ds))
      when (v > 0x10FFFF) (fail ("\\U" ++ ds ++ " is not a character"))
      return (chr v)
