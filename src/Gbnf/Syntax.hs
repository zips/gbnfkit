-- | The grammar format llama.cpp uses to constrain model output (GBNF), and
-- how to write it back out.
module Gbnf.Syntax
  ( Grammar (..)
  , Rule (..)
  , Expr (..)
  , ClassItem (..)
  , Pos (..)
  , noPos
  , render
  , renderExpr
  , renderLiteral
  , renderClass
  , refs
  ) where

import Data.Char (ord, toUpper)
import Data.List (intercalate)
import Numeric (showHex)

-- | A line and column in the grammar file, both from 1.
data Pos = Pos {posLine :: !Int, posColumn :: !Int}
  deriving (Eq, Ord, Show)

-- | For generated grammars, which have no file.
noPos :: Pos
noPos = Pos 0 0

data ClassItem = Single Char | Range Char Char
  deriving (Eq, Show)

data Expr
  = Alt [Expr]
  -- ^ one of these
  | Seq [Expr]
  -- ^ these in order; the empty sequence matches nothing, successfully
  | Lit String
  -- ^ exactly this text
  | Class Pos Bool [ClassItem]
  -- ^ one character from (or, when negated, not from) the set
  | AnyChar
  -- ^ any one character: .
  | Ref Pos String
  -- ^ another rule
  | Repeat Pos Expr Int (Maybe Int)
  -- ^ at least n times and at most m (or without limit)
  | Token Pos Bool String
  -- ^ a model token, <[123]> or <think>, or any token but it when negated (!<...>)
  deriving (Eq, Show)

data Rule = Rule {ruleName :: String, rulePos :: Pos, ruleBody :: Expr}
  deriving (Eq, Show)

newtype Grammar = Grammar {grammarRules :: [Rule]}
  deriving (Eq, Show)

-- | Every rule an expression refers to, with where.
refs :: Expr -> [(Pos, String)]
refs e = case e of
  Alt xs -> concatMap refs xs
  Seq xs -> concatMap refs xs
  Ref p n -> [(p, n)]
  Repeat _ x _ _ -> refs x
  _ -> []

render :: Grammar -> String
render (Grammar rs) = unlines (map line rs)
  where
    line r = case renderExpr (ruleBody r) of
      "" -> ruleName r ++ " ::= \"\""
      body@(' ' : _) -> ruleName r ++ " ::=" ++ body
      body -> ruleName r ++ " ::= " ++ body

renderExpr :: Expr -> String
renderExpr = top
  where
    top (Alt xs) = intercalate " | " (map inAlt xs)
    top e = inAlt e
    inAlt (Seq xs) = unwords (map inSeq (concatMap flat xs))
    inAlt e = inSeq e
    -- A sequence inside a sequence needs no parentheses.
    flat (Seq ys) = concatMap flat ys
    flat y = [y]
    inSeq e@(Alt _) = "(" ++ top e ++ ")"
    inSeq (Seq [x]) = inSeq x
    inSeq e@(Seq _) = "(" ++ top e ++ ")"
    inSeq e = atom e
    atom (Lit s) = renderLiteral s
    atom (Class _ neg items) = renderClass neg items
    atom AnyChar = "."
    atom (Ref _ n) = n
    atom (Token _ negated t) = (if negated then "!" else "") ++ "<" ++ t ++ ">"
    atom (Repeat _ x lo hi) = operand x ++ suffix lo hi
    atom e = "(" ++ top e ++ ")"
    operand (Seq [x@Repeat {}]) = "(" ++ top x ++ ")"
    operand (Seq [x]) = operand x
    operand x = case x of
      Lit _ -> atom x
      Class {} -> atom x
      AnyChar -> atom x
      Ref {} -> atom x
      Token {} -> atom x
      _ -> "(" ++ top x ++ ")"
    suffix 0 Nothing = "*"
    suffix 1 Nothing = "+"
    suffix 0 (Just 1) = "?"
    suffix lo Nothing = "{" ++ show lo ++ ",}"
    suffix lo (Just hi)
      | lo == hi = "{" ++ show lo ++ "}"
      | otherwise = "{" ++ show lo ++ "," ++ show hi ++ "}"

-- | A quoted literal, with the escapes llama.cpp understands.
renderLiteral :: String -> String
renderLiteral s = "\"" ++ concatMap escape s ++ "\""
  where
    escape '"' = "\\\""
    escape c = common c

renderClass :: Bool -> [ClassItem] -> String
renderClass neg items = "[" ++ (if neg then "^" else "") ++ concat (zipWith item [0 :: Int ..] items) ++ "]"
  where
    lastIndex = length items - 1
    -- A - is plain text first or last, and ^ anywhere but first. Elsewhere they
    -- are written in hex: older llama.cpp has no \- escape, and none has \^.
    item i (Single '-') | i == 0 || i == lastIndex = "-"
    item i (Single '^') | i > 0 || neg = "^"
    item _ (Single c) = classChar c
    item _ (Range a b) = classChar a ++ "-" ++ classChar b
    classChar c
      | c `elem` "][" = ['\\', c]
      | c `elem` "-^" = hex 2 c
      | otherwise = common c

common :: Char -> String
common c = case c of
  '\\' -> "\\\\"
  '\n' -> "\\n"
  '\r' -> "\\r"
  '\t' -> "\\t"
  _
    | ord c < 0x20 || ord c == 0x7f -> hex 2 c
    | otherwise -> [c]

hex :: Int -> Char -> String
hex width c = "\\x" ++ replicate (width - length digits) '0' ++ digits
  where
    digits = map toUpper (showHex (ord c) "")
