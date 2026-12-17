module Main (main) where

import Control.Monad (unless)
import Data.IORef
import Data.List (isInfixOf)
import qualified Data.Map.Strict as M
import Gbnf.Json
import Gbnf.Lint
import Gbnf.Match
import Gbnf.Parse
import Gbnf.Schema
import Gbnf.Syntax
import System.Exit (exitFailure)

-- A small test runner, so the tests need nothing beyond what GHC ships with.
main :: IO ()
main = do
  failures <- newIORef (0 :: Int)
  count <- newIORef (0 :: Int)
  let check name ok detail = do
        modifyIORef' count (+ 1)
        unless ok $ do
          modifyIORef' failures (+ 1)
          putStrLn ("FAIL " ++ name ++ "\n     " ++ detail)
  sequence_ (map (\t -> t check) tests)
  n <- readIORef count
  f <- readIORef failures
  putStrLn (show (n - f) ++ " passed, " ++ show f ++ " failed")
  unless (f == 0) exitFailure

type Check = String -> Bool -> String -> IO ()

grammarOf :: String -> Grammar
grammarOf src = either (error . ("test grammar does not parse: " ++)) id (parseGrammar "test" src)

messages :: String -> [(Severity, Int, String)]
messages src = [(issueSeverity i, posLine (issuePos i), issueMessage i) | i <- lint "root" (grammarOf src)]

has :: Severity -> String -> String -> Bool
has sev needle src = any (\(s, _, m) -> s == sev && needle `isInfixOf` m) (messages src)

matches :: String -> String -> Bool
matches src text = matchText (M.map ruleBody (definitions (grammarOf src))) "root" text == Right ()

failure :: String -> String -> Either Failure ()
failure src = matchText (M.map ruleBody (definitions (grammarOf src))) "root"

jsonGrammar :: String
jsonGrammar =
  unlines
    [ "root ::= value"
    , "value ::= object | array | string | number | (\"true\" | \"false\" | \"null\") ws"
    , "object ::= \"{\" ws ( string \":\" ws value (\",\" ws string \":\" ws value)* )? \"}\" ws"
    , "array ::= \"[\" ws ( value (\",\" ws value)* )? \"]\" ws"
    , "string ::= \"\\\"\" ( [^\"\\\\\\x7F\\x00-\\x1F] | \"\\\\\" ([\"\\\\bfnrt] | \"u\" [0-9a-fA-F]{4}) )* \"\\\"\" ws"
    , "number ::= \"-\"? (\"0\" | [1-9] [0-9]{0,15}) (\".\" [0-9]{1,16})? ([eE] [-+]? [0-9]{1,3})? ws"
    , "ws ::= | \" \" | \"\\n\" [ \\t]{0,20}"
    ]

tests :: [Check -> IO ()]
tests =
  [ \t -> do
      let g = grammarOf "root ::= \"a\" [b-d]* (x | \"y\"){2,3} .\nx ::= \"\\x41\\u00e9\\n\" [^\\]\\-] # comment\n"
      t "parses every kind of item" (length (grammarRules g) == 2) (show g)
      t "reads escapes" (ruleBody (grammarRules g !! 1) == Seq [Lit "A\233\n", Class (Pos 2 22) True [Single ']', Single '-']]) (show (grammarRules g !! 1))
  , \t -> do
      let g = grammarOf "root ::= ( \"a\"\n  | \"b\" )\n  # a comment line\nnext ::= x |\n  y\n"
      t "line breaks are allowed in parentheses and after |" (map ruleName (grammarRules g) == ["root", "next"]) (show g)
  , \t -> do
      let g = grammarOf "root ::= <think> !<[1,5-9]> \"x\"\n"
      t "token references parse" (ruleBody (head (grammarRules g)) == Seq [Token (Pos 1 10) False "think", Token (Pos 1 18) True "[1,5-9]", Lit "x"]) (show g)
  , \t -> do
      let err s = either id (const "parsed") (parseGrammar "g.gbnf" s)
      t "missing ::=" (err "root \"a\"\n" == "g.gbnf:1:6: error: unexpected \"\\\"\"; expected \"::=\" after the rule name") (err "root \"a\"\n")
      t "unclosed literal" ("expected the closing quote" `isInfixOf` err "root ::= \"abc\n") (err "root ::= \"abc\n")
      t "unknown escape" ("unknown escape \\q" `isInfixOf` err "root ::= \"\\q\"\n") (err "root ::= \"\\q\"\n")
      t "stray parenthesis" ("g.gbnf:1:14: error: unexpected ')'; expected an item" `isInfixOf` err "root ::= \"a\" )\n") (err "root ::= \"a\" )\n")
      t "repetition the wrong way round" ("{5,2}: the most repetitions is less than the least" `isInfixOf` err "root ::= \"a\"{5,2}\n") (err "root ::= \"a\"{5,2}\n")
      t "underscores are not allowed in names" ("g.gbnf:1:3: error: rule names can have letters, digits and dashes, but not _" `isInfixOf` err "my_rule ::= \"a\"\n") (err "my_rule ::= \"a\"\n")
  , \t -> do
      let src = "root ::= answer\nanswer ::= \"A: \" sentance\nsentence ::= [a-z]+\n"
      t "undefined rules get a suggestion" (has Error "rule \"sentance\" is not defined; did you mean \"sentence\"?" src) (show (messages src))
      t "unused rules are noticed" (has Warning "rule \"sentence\" is never used" src) (show (messages src))
      t "a missing root is an error" (has Error "there is no root rule" "start ::= \"a\"\n") (show (messages "start ::= \"a\"\n"))
  , \t -> do
      let direct = "root ::= list\nlist ::= list \",\" item | item\nitem ::= [0-9]\n"
          indirect = "root ::= a\na ::= b \"x\" | \"y\"\nb ::= c? a\nc ::= \"z\"\n"
          fine = "root ::= item (\",\" item)*\nitem ::= [0-9]+\n"
      t "direct left recursion" (has Error "left recursion: list -> list" direct) (show (messages direct))
      t "left recursion through an optional item" (has Error "left recursion: a -> b -> a" indirect) (show (messages indirect))
      t "repetition is not left recursion" (null (messages fine)) (show (messages fine))
  , \t -> do
      let src = "root ::= (\"a\"?)* ws\nws ::= [ \\t\\n]*\n"
      t "repeating something empty is an error" (has Error "repeats something that can match nothing" src) (show (messages src))
      t "unlimited whitespace is a warning" (has Warning "allows unlimited whitespace" src) (show (messages src))
      t "limited whitespace is fine" (null (messages "root ::= \"a\" ws\nws ::= [ \\t\\n]{0,20}\n")) (show (messages "root ::= \"a\" ws\nws ::= [ \\t\\n]{0,20}\n"))
  , \t -> do
      let src = "root ::= a b c d e\na ::= \"a\"{2001}\nb ::= \"b\"{0,2500}\nc ::= (\"x\" \"y\"?){0,1500}\nd ::= ([a-z]{0,50}){0,50}\ne ::= (\"z\"){0,1500} [0-9]{1,1999}\n"
          lineOf n = [(s, m) | (s, l, m) <- messages src, l == n]
      t "too many repetitions" (has Error "refuses more than 2000 repetitions" src) (show (lineOf 2))
      t "a limit above 2000 is no limit" (has Warning "treats a limit above 2000 as no limit" src) (show (lineOf 3))
      t "nested repetitions are counted like llama.cpp" (any (\(_, m) -> "about 3000 rules" `isInfixOf` m) (lineOf 4)) (show (lineOf 4))
      t "a group counts as a rule" (any (\(_, m) -> "about 2550 rules" `isInfixOf` m) (lineOf 5)) (show (lineOf 5))
      t "within the limits is fine" (null (lineOf 6)) (show (lineOf 6))
  , \t -> do
      let src = "root ::= \"a\"\nroot ::= \"b\"\n"
      t "a rule defined twice warns" (has Warning "is defined again here" src) (show (messages src))
      t "and the later definition wins, as in llama.cpp" (matches src "b" && not (matches src "a")) "matching"
  , \t -> do
      let src = "root ::= x\nx ::= \"a\" x\n"
      t "rules that can never finish are noticed" (has Warning "can never be completed" src) (show (messages src))
      t "an empty class is noticed" (has Warning "[] matches no character" "root ::= []\n") (show (messages "root ::= []\n"))
      t "a reversed range is noticed" (has Warning "is empty" "root ::= [z-a]\n") (show (messages "root ::= [z-a]\n"))
  , \t -> do
      t "the JSON grammar has no issues" (null (messages jsonGrammar)) (show (messages jsonGrammar))
      let good = ["{}", "[]", "{\"a\": 1, \"b\": [true, false, null], \"c\": {\"d\": \"e\\n\\u00e9\"}}", "-0.5e10", "\"caf\233\"", "[1,\n  2]"]
          bad = ["{", "{\"a\" 1}", "[1, 2,]", "01", "{'a': 1}", "\"\t\"", "[1]  ", "tru"]
      t "valid JSON matches" (all (matches jsonGrammar) good) (show [s | s <- good, not (matches jsonGrammar s)])
      t "invalid JSON does not" (not (any (matches jsonGrammar) bad)) (show [s | s <- bad, matches jsonGrammar s])
  , \t -> do
      t "failures point at the problem" (failure jsonGrammar "{\"a\": 1 \"b\": 2}" == Left (Failure 8 ["\",\"", "\"}\""])) (show (failure jsonGrammar "{\"a\": 1 \"b\": 2}"))
      t "extra text is reported" (failure jsonGrammar "[1] x" == Left (Failure 4 ["the end of the text"])) (show (failure jsonGrammar "[1] x"))
      t "a short text says what should come next" (failure "root ::= \"abc\"\n" "ab" == Left (Failure 2 ["\"c\""])) (show (failure "root ::= \"abc\"\n" "ab"))
  , \t -> do
      let ambiguous = "root ::= (\"a\" | \"ab\") (\"bc\" | \"c\")\n"
      t "ambiguous grammars are matched fully" (matches ambiguous "abc" && matches ambiguous "abbc" && not (matches ambiguous "abcc")) "abc / abbc / abcc"
      t "bounded repetition counts" (matches "root ::= \"x\"{2,3}\n" "xxx" && not (matches "root ::= \"x\"{2,3}\n" "xxxx") && not (matches "root ::= \"x\"{2,3}\n" "x")) "x{2,3}"
      t "any character and negated classes" (matches "root ::= . [^0-9]\n" "\233a" && not (matches "root ::= . [^0-9]\n" "a1")) ". [^0-9]"
      t "tokens cannot be matched as text" (not (matches "root ::= <think> \"x\"\n" "<think>x")) "<think>"
  , \t -> do
      let g = grammarOf "root ::= \"a\\\"b\" [\\]\\-^a-c] ( x | y )* z{2} w{1,}\nx ::= \"\\n\\t\\x01\"\n"
          again = grammarOf (render g)
      t "rendering and parsing again gives the same grammar" (stripPos again == stripPos g) (render g)
  , \t -> schemaTests t
  ]

-- Positions differ after rendering; compare the rest.
stripPos :: Grammar -> [(String, Expr)]
stripPos (Grammar rs) = [(ruleName r, strip (ruleBody r)) | r <- rs]
  where
    strip e = case e of
      Alt xs -> Alt (map strip xs)
      Seq xs -> Seq (map strip xs)
      Class _ n i -> Class noPos n i
      Ref _ n -> Ref noPos n
      Repeat _ x lo hi -> Repeat noPos (strip x) lo hi
      Token _ n s -> Token noPos n s
      _ -> e

schemaTests :: Check -> IO ()
schemaTests t = do
  let schema =
        unlines
          [ "{\"type\": \"object\","
          , " \"properties\": {"
          , "   \"name\": {\"type\": \"string\", \"minLength\": 1, \"maxLength\": 20},"
          , "   \"age\": {\"type\": \"integer\", \"minimum\": 0},"
          , "   \"tags\": {\"type\": \"array\", \"items\": {\"enum\": [\"a\", \"b\"]}, \"maxItems\": 2},"
          , "   \"address\": {\"$ref\": \"#/$defs/address\"},"
          , "   \"score\": {\"type\": [\"number\", \"null\"]},"
          , "   \"when\": {\"type\": \"string\", \"format\": \"date-time\"}"
          , " },"
          , " \"required\": [\"name\", \"age\"],"
          , " \"additionalProperties\": false,"
          , " \"$defs\": {\"address\": {\"type\": \"object\", \"properties\": {\"city\": {\"type\": \"string\"}, \"next\": {\"$ref\": \"#/$defs/address\"}}, \"required\": [\"city\"]}}"
          , "}"
          ]
      result = either Left fromSchema (parseJson "schema" schema)
  case result of
    Left err -> t "the schema converts" False err
    Right (g, notes) -> do
      let issues = lint "root" g
          bodies = M.map ruleBody (definitions g)
          ok text = matchText bodies "root" text == Right ()
          good =
            [ "{\"name\": \"Ada\", \"age\": 36}"
            , "{\"name\":\"Ada\",\"age\":0,\"tags\":[\"a\",\"b\"],\"address\":{\"city\":\"Paris\",\"next\":{\"city\":\"Rome\"}},\"score\":null,\"when\":\"2026-12-17T09:30:00Z\"}"
            , "{\"name\": \"x\", \"age\": 1, \"score\": -1.5e3}"
            ]
          bad =
            [ "{\"name\": \"Ada\"}"
            , "{\"age\": 36, \"name\": \"Ada\"}"
            , "{\"name\": \"\", \"age\": 1}"
            , "{\"name\": \"Ada\", \"age\": -1}"
            , "{\"name\": \"Ada\", \"age\": 1, \"tags\": [\"c\"]}"
            , "{\"name\": \"Ada\", \"age\": 1, \"tags\": [\"a\", \"a\", \"a\"]}"
            , "{\"name\": \"Ada\", \"age\": 1, \"address\": {}}"
            , "{\"name\": \"Ada\", \"age\": 1, \"when\": \"2026-12-17\"}"
            , "{\"name\": \"Ada\", \"age\": 1, \"other\": 2}"
            ]
      t "the generated grammar has no issues" (null issues) (show issues)
      t "instances of the schema match" (all ok good) (show [s | s <- good, not (ok s)] ++ "\n" ++ render g)
      t "other JSON does not" (not (any ok bad)) (show [s | s <- bad, ok s])
      t "nested objects get their own rules" (all (`M.member` bodies) ["address", "tags"]) (show (M.keys bodies))
      t "nothing unenforceable, nothing noted" (null notes) (show notes)
      let convert src = either Left fromSchema (parseJson "s" src)
      t "limits a grammar cannot enforce are noted" (either (const False) (not . null . snd) (convert "{\"type\": \"number\", \"maximum\": 5}")) "maximum"
      t "unsupported keywords say so" (either ("allOf" `isInfixOf`) (const False) (convert "{\"allOf\": [{\"type\": \"string\"}, {\"type\": \"number\"}]}")) "allOf"
      t "JSON round-trips" (fmap encode (parseJson "j" "{\"a\": [1, 2.50, \"\\u00e9\\n\"], \"b\": null}") == Right "{\"a\":[1,2.50,\"\233\\n\"],\"b\":null}") "encode"
