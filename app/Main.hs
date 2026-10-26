module Main (main) where

import Control.Exception (IOException, evaluate, try)
import Data.Tree (drawTree)
import MiniPython.ASTTree (toTree)
import MiniPython.Diagnostic (Diagnostic (..), Phase (Lexical), reportDiagnostics)
import MiniPython.Lexer (lexSource)
import MiniPython.ParserRD (parseRD)
import MiniPython.ParserPEG (parsePEG)
import MiniPython.ParserLALR (parseLALR)
import MiniPython.Source (SourcePos (..))
import MiniPython.Token (renderTokens)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (IOMode (ReadMode), hGetContents, hPutStrLn, hSetEncoding,
                  hSetNewlineMode, noNewlineTranslation, stderr, stdout, utf8, withFile)
import System.IO.Error (ioeGetErrorString)

main :: IO ()
main = do
  hSetEncoding stdout utf8
  hSetEncoding stderr utf8
  hSetNewlineMode stdout noNewlineTranslation
  hSetNewlineMode stderr noNewlineTranslation
  args <- getArgs
  case args of
    ["--lex", file] -> runFile Lex file
    ["--parse-rd", file] -> runFile RD file
    ["--parse-peg", file] -> runFile PEG file
    ["--parse-lalr", file] -> runFile LALR file
    ["--help"] -> putStrLn usage
    [file] | take 1 file /= "-" -> runFile RD file
    _ -> hPutStrLn stderr usage >> exitFailure

usage :: String
usage = unlines
  ["Uso: mpyc [OPCAO] <arquivo.mpy>",
   "  --lex       Imprime os tokens.",
   "  --parse-rd  Imprime a AST pelo parser descendente recursivo (padrao).",
   "  --parse-peg Imprime a AST pelo parser PEG.",
   "  --parse-lalr Imprime a AST pelo parser LALR (Happy).",
   "  --help      Exibe esta ajuda."]

data Mode = Lex | RD | PEG | LALR

runFile :: Mode -> FilePath -> IO ()
runFile mode file = do
  loaded <- try (readUtf8 file) :: IO (Either IOException String)
  case loaded of
    Left err -> reportDiagnostics [Diagnostic file (SourcePos 1 1) Lexical Nothing
                  ("cannot read file: " ++ ioeGetErrorString err)] >> exitFailure
    Right source -> case mode of
      Lex -> case lexSource file source of
        Left err -> reportDiagnostics [err] >> exitFailure
        Right tokens -> putStr (renderTokens tokens)
      _ -> case (case mode of { PEG -> parsePEG; LALR -> parseLALR; _ -> parseRD }) file source of
        Left err -> reportDiagnostics [err] >> exitFailure
        Right tree -> putStrLn (drawTree (toTree tree))

readUtf8 :: FilePath -> IO String
readUtf8 file = withFile file ReadMode $ \handle -> do
  hSetEncoding handle utf8
  contents <- hGetContents handle
  _ <- evaluate (length contents)
  pure contents
