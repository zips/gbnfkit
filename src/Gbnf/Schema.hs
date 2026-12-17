-- | A GBNF grammar from a JSON Schema, so a model can only write JSON that fits.
module Gbnf.Schema (fromSchema) where

import Control.Monad (forM, forM_, unless, when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict (StateT, gets, modify', runStateT)
import Data.Char (isAsciiLower, isAsciiUpper, isDigit, toLower)
import Data.List (intercalate, isPrefixOf, nub)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe)
import qualified Data.Set as S
import Gbnf.Json
import Gbnf.Parse (parseGrammar)
import Gbnf.Syntax

-- | The grammar, and notes on parts of the schema it cannot enforce.
fromSchema :: Value -> Either String (Grammar, [String])
fromSchema schema = do
  primitives <- either (Left . ("built-in rules: " ++)) Right (parseGrammar "built-in" primitiveText)
  let prims = M.fromList [(ruleName r, ruleBody r) | r <- grammarRules primitives]
      start = Gen [] (S.fromList ("root" : M.keys prims)) M.empty [] schema
  (body, gen) <- runStateT (convert "root" schema) start
  let generated = reverse (genRules gen)
      used = closure prims (concatMap (map snd . refs) (body : map snd generated))
      primRules = [Rule n noPos b | r <- grammarRules primitives, let n = ruleName r, n `S.member` used, let b = ruleBody r]
      grammar = Grammar (Rule "root" noPos body : [Rule n noPos e | (n, e) <- generated] ++ primRules)
  return (grammar, reverse (genNotes gen))

data Gen = Gen
  { genRules :: [(String, Expr)]
  , genTaken :: S.Set String
  , genDefs :: M.Map String String
  -- ^ $ref target -> rule name
  , genNotes :: [String]
  , genRoot :: Value
  }

type G = StateT Gen (Either String)

closure :: M.Map String Expr -> [String] -> S.Set String
closure prims = go S.empty
  where
    go seen [] = seen
    go seen (n : rest)
      | n `S.member` seen || n `M.notMember` prims = go seen rest
      | otherwise = go (S.insert n seen) (maybe [] (map snd . refs) (M.lookup n prims) ++ rest)

primitiveText :: String
primitiveText =
  unlines
    [ "ws ::= | \" \" | \"\\n\" [ \\t]{0,20}"
    , "value ::= object | array | string | number | boolean | null"
    , "object ::= \"{\" ws ( string \":\" ws value ( \",\" ws string \":\" ws value )* )? \"}\" ws"
    , "array ::= \"[\" ws ( value ( \",\" ws value )* )? \"]\" ws"
    , "string ::= \"\\\"\" char* \"\\\"\" ws"
    , "char ::= [^\"\\\\\\x7F\\x00-\\x1F] | \"\\\\\" ( [\"\\\\/bfnrt] | \"u\" [0-9a-fA-F]{4} )"
    , "number ::= \"-\"? integral ( \".\" [0-9]{1,16} )? ( [eE] [-+]? [0-9]{1,3} )? ws"
    , "integer ::= \"-\"? integral ws"
    , "natural ::= integral ws"
    , "integral ::= \"0\" | [1-9] [0-9]{0,15}"
    , "boolean ::= ( \"true\" | \"false\" ) ws"
    , "null ::= \"null\" ws"
    , "date ::= \"\\\"\" date-part \"\\\"\" ws"
    , "time ::= \"\\\"\" time-part \"\\\"\" ws"
    , "date-time ::= \"\\\"\" date-part \"T\" time-part \"\\\"\" ws"
    , "date-part ::= [0-9]{4} \"-\" ( \"0\" [1-9] | \"1\" [0-2] ) \"-\" ( \"0\" [1-9] | [12] [0-9] | \"3\" [01] )"
    , "time-part ::= ( [01] [0-9] | \"2\" [0-3] ) \":\" [0-5] [0-9] \":\" [0-5] [0-9] ( \".\" [0-9]{1,6} )? ( \"Z\" | [+-] ( [01] [0-9] | \"2\" [0-3] ) \":\" [0-5] [0-9] )"
    , "uuid ::= \"\\\"\" hex{8} \"-\" hex{4} \"-\" hex{4} \"-\" hex{4} \"-\" hex{12} \"\\\"\" ws"
    , "hex ::= [0-9a-fA-F]"
    ]

ws :: Expr
ws = Ref noPos "ws"

prim :: String -> Expr
prim = Ref noPos

lit :: String -> Expr
lit = Lit

note :: String -> G ()
note s = modify' $ \g -> g {genNotes = s : genNotes g}

-- | A free rule name based on a hint, such as a property name.
fresh :: String -> G String
fresh hint = do
  taken <- gets genTaken
  let base = case sanitize hint of "" -> "item"; b -> b
      name = head [c | c <- base : [base ++ "-" ++ show i | i <- [2 :: Int ..]], c `S.notMember` taken]
  modify' $ \g -> g {genTaken = S.insert name (genTaken g)}
  return name
  where
    sanitize = trim . collapse . map (\c -> if isAsciiLower c || isAsciiUpper c || isDigit c then toLower c else '-')
    collapse ('-' : '-' : rest) = collapse ('-' : rest)
    collapse (c : rest) = c : collapse rest
    collapse [] = []
    trim = reverse . dropWhile (== '-') . reverse . dropWhile (== '-')

addRule :: String -> Expr -> G ()
addRule n e = modify' $ \g -> g {genRules = (n, e) : genRules g}

-- | Give a nested object or array its own rule, so the grammar stays readable.
convertNamed :: String -> Value -> G Expr
convertNamed hint schema = do
  e <- convert hint schema
  if structure e
    then do
      n <- fresh hint
      addRule n e
      return (Ref noPos n)
    else return e
  where
    structure x = case x of
      Seq (Lit "{" : _) -> True
      Seq (Lit "[" : _) -> True
      Alt xs -> any structure xs
      _ -> False

convert :: String -> Value -> G Expr
convert hint schema = case schema of
  Bool True -> return (prim "value")
  Bool False -> lift (Left "a schema of false accepts nothing")
  Object [] -> return (prim "value")
  Object _ -> keyword
  _ -> lift (Left ("a schema must be an object or true/false, not " ++ encode schema))
  where
    key k = lookupKey k schema
    keyword
      | Just (String target) <- key "$ref" = reference target
      | Just v <- key "const" = return (Seq [lit (encode v), ws])
      | Just (Array vs) <- key "enum" = return (Seq [alternatives [lit (encode v) | v <- nub vs], ws])
      | Just (Array ss) <- key "anyOf" = alternatives <$> mapM (convert hint) ss
      | Just (Array ss) <- key "oneOf" = alternatives <$> mapM (convert hint) ss
      | Just (Array [s]) <- key "allOf" = convert hint s
      | Just (Array _) <- key "allOf" = lift (Left "allOf with more than one schema is not supported; merge them into one")
      | Just (Array ts) <- key "type" = alternatives <$> forM ts (\t -> byType t)
      | Just t <- key "type" = byType t
      | Just _ <- key "properties" = byType (String "object")
      | Just _ <- key "items" = byType (String "array")
      | Just _ <- key "prefixItems" = byType (String "array")
      | otherwise = return (prim "value")
    byType t = case t of
      String "object" -> objectSchema hint schema
      String "array" -> arraySchema hint schema
      String "string" -> stringSchema schema
      String "integer" -> integerSchema schema
      String "number" -> do
        bounds schema
        return (prim "number")
      String "boolean" -> return (prim "boolean")
      String "null" -> return (prim "null")
      _ -> lift (Left ("unknown type " ++ encode t))

alternatives :: [Expr] -> Expr
alternatives [x] = x
alternatives xs = Alt xs

bounds :: Value -> G ()
bounds schema =
  unless (null present) $
    note (intercalate ", " present ++ ": not enforced by the grammar, so check " ++ (if length present == 1 then "it" else "them") ++ " in your code")
  where
    present = [k | k <- ["minimum", "maximum", "exclusiveMinimum", "exclusiveMaximum", "multipleOf"], Just _ <- [lookupKey k schema]]

integerSchema :: Value -> G Expr
integerSchema schema = do
  let nonNegative = case (lookupKey "minimum" schema, lookupKey "exclusiveMinimum" schema) of
        (Just (Number n), _) -> not ("-" `isPrefixOf` n)
        (_, Just (Number n)) -> not ("-" `isPrefixOf` n)
        _ -> False
      others = Object [(k, v) | Object kvs <- [schema], (k, v) <- kvs, k `notElem` ["minimum", "exclusiveMinimum"] || not nonNegative]
  bounds others
  return (prim (if nonNegative then "natural" else "integer"))

stringSchema :: Value -> G Expr
stringSchema schema = case lookupKey "format" schema of
  Just (String f) | f `elem` ["date", "time", "date-time", "uuid"] -> return (prim f)
  _ -> do
    case lookupKey "pattern" schema of
      Just _ -> note "pattern is not enforced: strings that do not match it can still be written"
      Nothing -> return ()
    case lookupKey "format" schema of
      Just (String f) -> note ("format " ++ f ++ " is not enforced (date, time, date-time and uuid are)")
      _ -> return ()
    let lo = intKey "minLength" schema
        hi = intKey "maxLength" schema
    if lo == Nothing && hi == Nothing
      then return (prim "string")
      else return (Seq [lit "\"", Repeat noPos (prim "char") (fromMaybe 0 lo) hi, lit "\"", ws])

intKey :: String -> Value -> Maybe Int
intKey k schema = case lookupKey k schema of
  Just (Number n) | all isDigit n -> Just (read n)
  _ -> Nothing

objectSchema :: String -> Value -> G Expr
objectSchema hint schema = do
  let props = case lookupKey "properties" schema of
        Just (Object kvs) -> kvs
        _ -> []
      required = case lookupKey "required" schema of
        Just (Array rs) -> [r | String r <- rs]
        _ -> []
      extra = lookupKey "additionalProperties" schema
  forM_ [r | r <- required, r `notElem` map fst props] $ \r ->
    lift (Left ("required property " ++ show r ++ " is not in properties"))
  if null props
    then do
      valueRule <- case extra of
        Just (Bool False) -> return Nothing
        Just s@(Object _) -> Just <$> convertNamed (hint ++ "-value") s
        _ -> return (Just (prim "value"))
      body <- case valueRule of
        Nothing -> return (Seq [lit "{", ws, lit "}", ws])
        Just v -> do
          let pair = Seq [prim "string", lit ":", ws, v]
          return (Seq [lit "{", ws, Repeat noPos (Seq [pair, Repeat noPos (Seq [lit ",", ws, pair]) 0 Nothing]) 0 (Just 1), lit "}", ws])
      return body
    else do
      case extra of
        Just (Bool False) -> return ()
        Nothing -> return ()
        _ -> note ("additional properties of " ++ hint ++ " are allowed by the schema but not generated")
      pairs <- forM props $ \(k, s) -> do
        v <- convertNamed k s
        return (k, Seq [lit (encode (String k)), ws, lit ":", ws, v])
      -- Required properties first, then optional ones, each in schema order.
      let req = [p | (k, p) <- pairs, k `elem` required]
          opt = [p | (k, p) <- pairs, k `notElem` required]
          comma p = Seq [lit ",", ws, p]
          optional x = Repeat noPos x 0 (Just 1)
          inner = case req of
            (r : rs) -> Seq ([r] ++ map comma rs ++ map (optional . comma) opt)
            [] -> optional (alternatives [Seq (o : map (optional . comma) later) | (o : later) <- tailsOf opt])
      when (length opt > 8 && null req) $
        note ("object " ++ hint ++ " has many optional properties; the grammar for it is large")
      return (Seq [lit "{", ws, inner, lit "}", ws])
  where
    tailsOf xs = takeWhile (not . null) (iterate (drop 1) xs)

arraySchema :: String -> Value -> G Expr
arraySchema hint schema = case lookupKey "prefixItems" schema of
  Just (Array ss) -> do
    items <- forM (zip [1 :: Int ..] ss) $ \(i, s) -> convertNamed (hint ++ "-" ++ show i) s
    let commas = case items of
          (x : xs) -> x : concat [[lit ",", ws, y] | y <- xs]
          [] -> []
    return (Seq ([lit "[", ws] ++ commas ++ [lit "]", ws]))
  _ -> do
    item <- case lookupKey "items" schema of
      Just s -> convertNamed (hint ++ "-item") s
      Nothing -> return (prim "value")
    let lo = fromMaybe 0 (intKey "minItems" schema)
        hi = intKey "maxItems" schema
        more = Seq [lit ",", ws, item]
        list
          | hi == Just 0 = Seq []
          | lo == 0 = Repeat noPos (Seq [item, Repeat noPos more 0 (subtract 1 <$> hi)]) 0 (Just 1)
          | otherwise = Seq [item, Repeat noPos more (lo - 1) (subtract 1 <$> hi)]
    return (Seq [lit "[", ws, list, lit "]", ws])

reference :: String -> G Expr
reference target = do
  known <- gets (M.lookup target . genDefs)
  case known of
    Just n -> return (Ref noPos n)
    Nothing -> do
      root <- gets genRoot
      (hint, schema) <- case target of
        "#" -> return ("root-schema", root)
        _
          | Just path <- stripAny ["#/$defs/", "#/definitions/"] target -> do
              let section = if "#/$defs/" `isPrefixOf` target then "$defs" else "definitions"
              case lookupKey section root >>= lookupKey path of
                Just s -> return (path, s)
                Nothing -> lift (Left ("$ref " ++ target ++ " points to nothing"))
          | otherwise -> lift (Left ("$ref " ++ target ++ " is not supported; only references into $defs or definitions in the same file are"))
      n <- fresh hint
      modify' $ \g -> g {genDefs = M.insert target n (genDefs g)}
      -- Reserve the spot first so the rule comes before what it uses.
      addRule n (Seq [])
      body <- convert hint schema
      modify' $ \g -> g {genRules = [(k, if k == n then body else e) | (k, e) <- genRules g]}
      return (Ref noPos n)
  where
    stripAny prefixes s = case [drop (length p) s | p <- prefixes, p `isPrefixOf` s] of
      (x : _) -> Just x
      [] -> Nothing
