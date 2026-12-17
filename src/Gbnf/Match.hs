-- | Does a text match a grammar? Works for any grammar llama.cpp accepts,
-- ambiguous ones included, and says where a text that does not match goes wrong.
module Gbnf.Match
  ( Failure (..)
  , matchText
  ) where

import Control.Monad (foldM)
import Control.Monad.Trans.State.Strict (State, gets, modify', runState)
import Data.Array.Unboxed (UArray, bounds, listArray, (!))
import qualified Data.IntSet as IS
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Gbnf.Syntax

-- | Where the text stopped matching (0-based offset) and what could have come
-- next there.
data Failure = Failure {failOffset :: Int, failExpected :: [String]}
  deriving (Eq, Show)

data St = St
  { memo :: !(M.Map (String, Int) IS.IntSet)
  , furthest :: !Int
  , expected :: !(S.Set String)
  }

type M = State St

-- | Match the whole text against a rule. The grammar must have no left
-- recursion (check it first).
matchText :: M.Map String Expr -> String -> String -> Either Failure ()
matchText bodies start text
  | n `IS.member` ends = Right ()
  | otherwise = Left (Failure offset (S.toList wanted))
  where
    n = length text
    input = listArray (0, n - 1) text :: UArray Int Char
    (ends, final) = runState (rule start 0) (St M.empty (-1) S.empty)
    -- Text left over after a full match counts as a failure at its start.
    longest = if IS.null ends then -1 else IS.findMax ends
    (offset, wanted)
      | longest >= furthest final && longest < n = (longest, S.insert "the end of the text" (if longest == furthest final then expected final else S.empty))
      | otherwise = (max 0 (furthest final), expected final)

    at i = if i < n && i >= fst (bounds input) then Just (input ! i) else Nothing

    miss i what = modify' $ \s -> case compare i (furthest s) of
      GT -> s {furthest = i, expected = S.singleton what}
      EQ -> s {expected = S.insert what (expected s)}
      LT -> s

    rule :: String -> Int -> M IS.IntSet
    rule name i = do
      known <- gets (M.lookup (name, i) . memo)
      case known of
        Just r -> return r
        Nothing -> case M.lookup name bodies of
          Nothing -> return IS.empty
          Just body -> do
            -- Mark it in progress, so a cycle cannot loop forever.
            modify' $ \s -> s {memo = M.insert (name, i) IS.empty (memo s)}
            r <- expr body i
            modify' $ \s -> s {memo = M.insert (name, i) r (memo s)}
            return r

    expr e i = case e of
      Lit s -> literal s i
      Class _ negated items -> case at i of
        Just c | inClass items c /= negated -> return (IS.singleton (i + 1))
        _ -> miss i (renderClass negated items) >> return IS.empty
      AnyChar -> case at i of
        Just _ -> return (IS.singleton (i + 1))
        Nothing -> miss i "any character" >> return IS.empty
      Ref _ name -> rule name i
      Token {} -> miss i (renderExpr e ++ " (a model token; gbnfkit can only match text)") >> return IS.empty
      Alt xs -> IS.unions <$> mapM (`expr` i) xs
      Seq xs -> foldM (\starts x -> IS.unions <$> mapM (expr x) (IS.toList starts)) (IS.singleton i) xs
      Repeat _ x lo hi -> repeatFrom x lo hi i

    literal s i = case s of
      [] -> return (IS.singleton i)
      (c : rest) -> case at i of
        Just d | d == c -> literal rest (i + 1)
        _ -> miss i (renderLiteral s) >> return IS.empty

    -- Positions after k repetitions, for each k from 0 up to the limit. Once
    -- the minimum is met, a position seen before adds nothing new.
    repeatFrom x lo hi i = go 0 (IS.singleton i) IS.empty
      where
        go k current done
          | IS.null current = return done
          | otherwise = do
              let done' = if k >= lo then IS.union done current else done
              if Just k == hi
                then return done'
                else do
                  next <- IS.unions <$> mapM (expr x) (IS.toList current)
                  let next' = if k >= lo then IS.difference next done' else next
                  go (k + 1) next' done'

inClass :: [ClassItem] -> Char -> Bool
inClass items c = any hit items
  where
    hit (Single a) = a == c
    hit (Range a b) = a <= c && c <= b
