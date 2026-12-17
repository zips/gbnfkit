-- | Mistakes that make llama.cpp reject a grammar, or make a model misbehave
-- under it.
module Gbnf.Lint
  ( Severity (..)
  , Issue (..)
  , lint
  , definitions
  , nullableRules
  , leftRecursion
  ) where

import Data.Char (isSpace)
import Data.List (intercalate, minimumBy, nub, sortOn)
import qualified Data.Map.Strict as M
import Data.Maybe (mapMaybe)
import Data.Ord (comparing)
import qualified Data.Set as S
import Gbnf.Syntax

data Severity = Error | Warning
  deriving (Eq, Ord, Show)

data Issue = Issue {issueSeverity :: Severity, issuePos :: Pos, issueMessage :: String}
  deriving (Eq, Show)

-- | The rules by name. Like llama.cpp, a later definition replaces an earlier one.
definitions :: Grammar -> M.Map String Rule
definitions (Grammar rs) = M.fromList [(ruleName r, r) | r <- rs]

-- | Rules that can match the empty string.
nullableRules :: M.Map String Expr -> S.Set String
nullableRules bodies = go S.empty
  where
    go s =
      let s' = S.fromList [n | (n, e) <- M.toList bodies, nullable s e]
       in if s' == s then s else go s'

nullable :: S.Set String -> Expr -> Bool
nullable s e = case e of
  Alt xs -> any (nullable s) xs
  Seq xs -> all (nullable s) xs
  Lit str -> null str
  Class {} -> False
  AnyChar -> False
  Ref _ n -> n `S.member` s
  Repeat _ x lo _ -> lo == 0 || nullable s x
  Token {} -> False

-- | Rules that can match some finite text. A reference to an undefined rule
-- counts as fine here, since that is reported on its own.
productiveRules :: M.Map String Expr -> S.Set String
productiveRules bodies = go S.empty
  where
    go s =
      let s' = S.fromList [n | (n, e) <- M.toList bodies, productive s e]
       in if s' == s then s else go s'
    productive s e = case e of
      Alt xs -> any (productive s) xs
      Seq xs -> all (productive s) xs
      Lit _ -> True
      Class _ negated items -> negated || not (null items)
      AnyChar -> True
      Ref _ n -> n `S.member` s || n `M.notMember` bodies
      Repeat _ x lo _ -> lo == 0 || productive s x
      Token {} -> True

-- | The rules an expression can begin with.
leftRefs :: S.Set String -> Expr -> [String]
leftRefs nul e = case e of
  Alt xs -> concatMap (leftRefs nul) xs
  Seq xs -> go xs
  Ref _ n -> [n]
  Repeat _ x _ _ -> leftRefs nul x
  _ -> []
  where
    go [] = []
    go (y : ys) = leftRefs nul y ++ (if nullable nul y then go ys else [])

-- | Each cycle of rules that can begin with themselves, once, starting from
-- the rule defined first.
leftRecursion :: Grammar -> [[String]]
leftRecursion g = nub (mapMaybe cycleFrom order)
  where
    defs = definitions g
    bodies = M.map ruleBody defs
    nul = nullableRules bodies
    order = nub (map ruleName (grammarRules g))
    edges n = [m | m <- maybe [] (leftRefs nul) (M.lookup n bodies), m `M.member` bodies]
    rank n = maybe maxBound posLine (rulePos <$> M.lookup n defs) :: Int
    -- The shortest path from a rule back to itself, rotated to start at its first rule.
    cycleFrom start = rotate <$> search [[start]] (S.singleton start)
      where
        search [] _ = Nothing
        search (path : queue) seen =
          let here = head path
              nexts = edges here
           in if start `elem` nexts
                then Just (reverse path)
                else
                  let fresh = [m | m <- nexts, m `S.notMember` seen]
                   in search (queue ++ [m : path | m <- fresh]) (foldr S.insert seen fresh)
    rotate xs =
      let first = minimumBy (comparing (\n -> (rank n, n))) xs
          (a, b) = break (== first) xs
       in b ++ a

lint :: String -> Grammar -> [Issue]
lint root g = sortOn (\i -> (issuePos i, issueSeverity i)) issues
  where
    rules = grammarRules g
    defs = definitions g
    bodies = M.map ruleBody defs
    names = M.keys defs
    nul = nullableRules bodies
    productive = productiveRules bodies
    allRefs = concatMap (refs . ruleBody) rules

    issues =
      duplicates ++ missingRoot ++ undefinedRefs ++ unreachable ++ leftRecursive
        ++ unproductive ++ concatMap (exprIssues . ruleBody) rules

    duplicates =
      [ Issue Warning (rulePos r) ("rule " ++ quote (ruleName r) ++ " is defined again here; llama.cpp keeps only this definition (the first is on line " ++ show (posLine (rulePos first)) ++ ")")
      | (i, r) <- zip [0 :: Int ..] rules
      , let earlier = [p | (j, p) <- zip [0 ..] rules, j < i, ruleName p == ruleName r]
      , not (null earlier)
      , let first = head earlier
      ]

    missingRoot =
      [ Issue Error (Pos 1 1) $
          if root == "root"
            then "there is no root rule; llama.cpp starts from the rule named root"
            else "there is no rule named " ++ quote root
      | root `M.notMember` defs
      ]

    undefinedRefs =
      [ Issue Error p ("rule " ++ quote n ++ " is not defined" ++ suggestion n)
      | (p, n) <- allRefs
      , n `M.notMember` defs
      ]
    suggestion n = case sortOn fst [(distance n m, m) | m <- names, distance n m <= max 1 (length n `div` 4)] of
      ((_, m) : _) -> "; did you mean " ++ quote m ++ "?"
      [] -> ""

    reachable = go S.empty [root | root `M.member` defs]
      where
        go seen [] = seen
        go seen (n : rest)
          | n `S.member` seen = go seen rest
          | otherwise =
              let next = [m | (_, m) <- maybe [] (refs . ruleBody) (M.lookup n defs), m `M.member` defs]
               in go (S.insert n seen) (next ++ rest)
    unreachable =
      [ Issue Warning (rulePos r) ("rule " ++ quote (ruleName r) ++ " is never used: nothing reachable from " ++ root ++ " refers to it")
      | root `M.member` defs
      , r <- M.elems defs
      , ruleName r `S.notMember` reachable
      ]

    leftRecursive =
      [ Issue Error (maybe noPos rulePos (M.lookup (head cycle') defs)) $
          "left recursion: " ++ intercalate " -> " (cycle' ++ [head cycle'])
            ++ " can come back to itself without reading any text, and llama.cpp rejects that; use repetition instead, such as list ::= item (\",\" item)*"
      | cycle' <- leftRecursion g
      ]

    unproductive =
      [ Issue Warning (rulePos r) ("rule " ++ quote (ruleName r) ++ " can never be completed: every way through it needs itself again")
      | r <- M.elems defs
      , ruleName r `S.notMember` productive
      ]

    exprIssues e = case e of
      Alt xs -> concatMap exprIssues xs
      Seq xs -> concatMap exprIssues xs
      Class p negated items ->
        [Issue Warning p "[] matches no character" | not negated, null items]
          ++ [ Issue Warning p ("the range " ++ renderClass False [Range a b] ++ " is empty: " ++ show a ++ " comes after " ++ show b)
             | Range a b <- items
             , a > b
             ]
      Repeat p x _ hi ->
        exprIssues x
          ++ [ Issue Error p (renderExpr e ++ " repeats something that can match nothing; llama.cpp turns that into left recursion and rejects the grammar")
             | hi == Nothing
             , nullable nul x
             ]
          ++ [ Issue Warning p (renderExpr e ++ " allows unlimited whitespace, so a model can keep adding spaces or new lines and never finish; give it a limit, such as {0,20}")
             | hi == Nothing
             , whitespaceOnly x
             , not (nullable nul x)
             ]
          ++ repetitionLimits e
      _ -> []

    -- llama.cpp writes repetitions out as extra rules and stops at 2000.
    repetitionLimits e = case e of
      Repeat p x lo hi ->
        [ Issue Error p (renderExpr e ++ ": llama.cpp refuses more than " ++ show limit ++ " repetitions")
        | lo > limit
        ]
          ++ [ Issue Warning p (renderExpr e ++ ": llama.cpp treats a limit above " ++ show limit ++ " as no limit at all")
             | Just h <- [hi]
             , h > limit
             , lo <= limit
             ]
          ++ [ Issue Error p (renderExpr e ++ " expands into about " ++ show total ++ " rules in llama.cpp, more than the " ++ show limit ++ " it allows; repeat less, or nest less inside the repetition")
             | lo <= limit
             , let total = generated x * times lo hi
             , total > limit
             ]
      _ -> []
    limit = 2000 :: Int
    firstSeen = M.fromListWith min ([(ruleName r, rulePos r) | r <- rules] ++ [(n, p) | (p, n) <- allRefs])
    times lo hi = case hi of
      Just h | h > 0 && h <= limit -> h
      _ -> max 1 lo
    -- The rules llama.cpp makes for an item, as it counts them.
    generated x = case x of
      Repeat _ y lo hi -> generated y * times lo hi
      Seq _ -> group x
      Alt _ -> group x
      _ -> 1
    group x = 1 + made x
    made x = case x of
      Seq ys -> sum (map made ys)
      Alt ys -> sum (map made ys)
      Repeat _ y lo hi -> made' y + (case hi of Just h | h <= limit -> h - lo; _ -> 1)
      -- A name llama.cpp has not seen yet gets a new rule number too.
      Ref p n | M.lookup n firstSeen == Just p -> 1
      _ -> 0
    made' y = case y of
      Seq _ -> group y
      Alt _ -> group y
      _ -> made y

    whitespaceOnly x = case x of
      Class _ False items@(_ : _) -> all isWhitespaceItem items
      Lit s@(_ : _) -> all isSpace s
      Alt xs -> all whitespaceOnly xs
      Seq [y] -> whitespaceOnly y
      Ref _ n -> maybe False whitespaceOnlyRule (M.lookup n bodies)
      _ -> False
    -- One level deep is enough for the usual ws ::= [ \t\n] spellings.
    whitespaceOnlyRule body = case body of
      Class _ False items@(_ : _) -> all isWhitespaceItem items
      Lit s@(_ : _) -> all isSpace s
      Alt xs -> all (\y -> case y of Class _ False is@(_ : _) -> all isWhitespaceItem is; Lit s@(_ : _) -> all isSpace s; _ -> False) xs
      _ -> False
    isWhitespaceItem (Single c) = isSpace c
    isWhitespaceItem (Range a b) = all isSpace [a .. b]

quote :: String -> String
quote s = "\"" ++ s ++ "\""

-- | Edit distance, for suggesting the rule someone meant.
distance :: String -> String -> Int
distance a b = last (foldl step [0 .. length a] b)
  where
    step prev@(p : ps) c = scanl compute (p + 1) (zip3 a prev ps)
      where
        compute left (x, diag, up) = minimum [up + 1, left + 1, diag + fromEnum (x /= c)]
    step [] _ = []
