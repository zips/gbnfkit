module Main (main) where

import Control.Exception (IOException, try)
import Control.Monad (forM, forM_, unless, when)
import Data.List (intercalate, isPrefixOf, sort)
import qualified Data.Map.Strict as M
import Gbnf.Json (parseJson)
import Gbnf.Lint
import Gbnf.Match
import Gbnf.Parse
import Gbnf.Schema
import Gbnf.Syntax
import System.Environment (getArgs)
import System.Exit
import System.IO

version :: String
version = "0.1.0"

usage :: String
usage =
  unlines
    [ "Usage: gbnfkit COMMAND [options]"
    , ""
    , "Check, test and generate GBNF grammars for llama.cpp, so a model's output"
    , "follows the format you need."
    , ""
    , "  check FILE...            find what llama.cpp would reject or a model would get stuck on"
    , "    --root NAME              the rule generation starts from (root)"
    , "    --strict                 fail on warnings too"
    , ""
    , "  test FILE [TEXT]         does TEXT (or standard input) match the grammar?"
    , "    --input PATH             read the text from a file"
    , "    --cases PATH             lines starting with + must match, lines with - must not"
    , "    --root NAME              match against this rule instead of root"
    , ""
    , "  from-schema SCHEMA       write a grammar that only allows JSON fitting a JSON Schema"
    , "    -o FILE                  write it to FILE"
    , ""
    , "Exit status: 0 when all is well, 1 when there are problems or no match, 2 for bad usage."
    ]

data Opts = Opts
  { optFiles :: [String]
  , optRoot :: String
  , optStrict :: Bool
  , optInput :: Maybe FilePath
  , optCases :: Maybe FilePath
  , optOutput :: Maybe FilePath
  }

parseOpts :: [String] -> Either String Opts
parseOpts = go (Opts [] "root" False Nothing Nothing Nothing)
  where
    go o args = case args of
      [] -> Right o {optFiles = reverse (optFiles o)}
      ("--root" : v : rest) -> go o {optRoot = v} rest
      ("--strict" : rest) -> go o {optStrict = True} rest
      ("--input" : v : rest) -> go o {optInput = Just v} rest
      ("--cases" : v : rest) -> go o {optCases = Just v} rest
      ("-o" : v : rest) -> go o {optOutput = Just v} rest
      (flag : [])
        | flag `elem` ["--root", "--input", "--cases", "-o"] -> Left (flag ++ " needs a value")
      (a : rest)
        | "-" `isPrefixOf` a && a /= "-" -> Left ("unknown option " ++ a ++ " (see gbnfkit --help)")
        | otherwise -> go o {optFiles = a : optFiles o} rest

main :: IO ()
main = do
  mapM_ (`hSetEncoding` utf8) [stdout, stderr]
  args <- getArgs
  case args of
    [] -> putStr usage >> exitWith (ExitFailure 2)
    (cmd : rest)
      | cmd `elem` ["-h", "--help", "help"] -> putStr usage
      | cmd `elem` ["--version", "version"] -> putStrLn ("gbnfkit " ++ version)
      | otherwise -> case parseOpts rest of
          Left err -> failWith err
          Right o -> case cmd of
            "check" -> check o
            "test" -> test o
            "from-schema" -> schemaCommand o
            _ -> failWith ("unknown command " ++ cmd ++ " (see gbnfkit --help)")

failWith :: String -> IO a
failWith msg = hPutStrLn stderr ("gbnfkit: " ++ msg) >> exitWith (ExitFailure 2)

readUtf8 :: FilePath -> IO String
readUtf8 path = do
  result <- try $ do
    h <- if path == "-" then return stdin else openFile path ReadMode
    hSetEncoding h utf8
    s <- hGetContents h
    length s `seq` return s
  case result of
    Left e -> failWith ("cannot read " ++ path ++ ": " ++ show (e :: IOException))
    Right s -> return s

showIssue :: FilePath -> Issue -> String
showIssue file (Issue sev p msg) =
  file ++ ":" ++ show (posLine p) ++ ":" ++ show (posColumn p) ++ ": "
    ++ (if sev == Error then "error" else "warning") ++ ": " ++ msg

check :: Opts -> IO ()
check o = do
  when (null (optFiles o)) (failWith "give the grammar file to check")
  results <- forM (optFiles o) $ \file -> do
    source <- readUtf8 file
    case parseGrammar file source of
      Left err -> putStrLn err >> return False
      Right g -> do
        let issues = lint (optRoot o) g
            errors = length [i | i <- issues, issueSeverity i == Error]
            warnings = length issues - errors
        mapM_ (putStrLn . showIssue file) issues
        putStrLn $
          if null issues
            then file ++ ": ok, " ++ plural (length (grammarRules g)) "rule"
            else file ++ ": " ++ plural errors "error" ++ ", " ++ plural warnings "warning"
        return (errors == 0 && (warnings == 0 || not (optStrict o)))
  unless (and results) (exitWith (ExitFailure 1))

plural :: Int -> String -> String
plural n word = show n ++ " " ++ word ++ (if n == 1 then "" else "s")

-- | Load a grammar for matching, stopping if llama.cpp would not accept it.
loadForMatching :: Opts -> IO (FilePath, M.Map String Expr)
loadForMatching o = case optFiles o of
  [] -> failWith "give the grammar file"
  (file : _) -> do
    source <- readUtf8 file
    g <- either failWith return (parseGrammar file source)
    let fatal = [i | i <- lint (optRoot o) g, issueSeverity i == Error]
    unless (null fatal) $ do
      mapM_ (hPutStrLn stderr . showIssue file) fatal
      failWith "fix the grammar first (gbnfkit check shows every problem)"
    return (file, M.map ruleBody (definitions g))

test :: Opts -> IO ()
test o = do
  (_, bodies) <- loadForMatching o
  case optCases o of
    Just path -> runCases o bodies path
    Nothing -> do
      text <- case (drop 1 (optFiles o), optInput o) of
        ([t], Nothing) -> return t
        ([], Just path) -> readUtf8 path
        ([], Nothing) -> readUtf8 "-"
        _ -> failWith "give the text, or --input FILE, not both"
      case matchText bodies (optRoot o) text of
        Right () -> putStrLn ("matches " ++ optRoot o)
        Left failure -> do
          putStr (explain text failure)
          exitWith (ExitFailure 1)

explain :: String -> Failure -> String
explain text (Failure offset wanted) =
  unlines
    [ "no match at line " ++ show lineNo ++ ", column " ++ show col ++ ":"
    , "  " ++ shown
    , "  " ++ replicate caret ' ' ++ "^"
    , "expected " ++ (case wanted of [w] -> w; ws -> "one of: " ++ unwords (sort ws))
    ]
  where
    before = take offset text
    lineNo = 1 + length (filter (== '\n') before)
    lineStart = reverse (takeWhile (/= '\n') (reverse before))
    col = length lineStart + 1
    lineText = takeWhile (/= '\n') (drop (offset - length lineStart) text)
    -- Keep long lines readable: show at most 60 characters before the problem.
    cut = max 0 (length lineStart - 60)
    shown = (if cut > 0 then "..." else "") ++ take 120 (drop cut lineText)
    caret = length lineStart - cut + (if cut > 0 then 3 else 0)

runCases :: Opts -> M.Map String Expr -> FilePath -> IO ()
runCases o bodies path = do
  source <- readUtf8 path
  let cases = [(n, c == '+', unescape (dropWhile (== ' ') rest)) | (n, c : rest) <- zip [1 :: Int ..] (lines source), c `elem` "+-"]
  when (null cases) (failWith (path ++ " has no cases: start lines with + (should match) or - (should not)"))
  wrong <- fmap concat . forM cases $ \(n, shouldMatch, text) -> do
    let result = matchText bodies (optRoot o) text
    case (shouldMatch, result) of
      (True, Left failure) -> do
        putStr (path ++ ":" ++ show n ++ ": should match but does not\n" ++ indent (explain text failure))
        return [n]
      (False, Right ()) -> do
        putStrLn (path ++ ":" ++ show n ++ ": should not match but does: " ++ text)
        return [n]
      _ -> return []
  putStrLn $
    plural (length cases) "case" ++ ": "
      ++ (if null wrong then "all as expected" else show (length cases - length wrong) ++ " as expected, " ++ show (length wrong) ++ " not")
  unless (null wrong) (exitWith (ExitFailure 1))
  where
    indent = unlines . map ("  " ++) . lines
    unescape s = case s of
      '\\' : 'n' : rest -> '\n' : unescape rest
      '\\' : 't' : rest -> '\t' : unescape rest
      '\\' : '\\' : rest -> '\\' : unescape rest
      c : rest -> c : unescape rest
      [] -> []

schemaCommand :: Opts -> IO ()
schemaCommand o = case optFiles o of
  [file] -> do
    source <- readUtf8 file
    json <- either (\e -> failWith (file ++ " is not valid JSON: " ++ e)) return (parseJson file source)
    (g, notes) <- either (\e -> failWith (file ++ ": " ++ e)) return (fromSchema json)
    forM_ notes $ \n -> hPutStrLn stderr ("note: " ++ n)
    let issues = lint "root" g
        problems = [i | i <- issues, issueSeverity i == Error]
    forM_ [i | i <- issues, issueSeverity i == Warning] $ \i -> hPutStrLn stderr ("note: " ++ issueMessage i)
    unless (null problems) $
      failWith ("the generated grammar has problems, please report this: " ++ intercalate "; " (map issueMessage problems))
    case optOutput o of
      Nothing -> putStr (render g)
      Just out -> do
        h <- openFile out WriteMode
        hSetEncoding h utf8
        hPutStr h (render g)
        hClose h
        hPutStrLn stderr ("wrote " ++ out ++ " (" ++ plural (length (grammarRules g)) "rule" ++ ")")
  [] -> failWith "give the JSON Schema file"
  _ -> failWith "give one schema file"
