-- | Analisador lexico manual, conforme a secao 2 do TP1.
module MiniPython.Lexer (lexSource) where

import Data.List (find, foldl', isPrefixOf)
import MiniPython.Diagnostic (Diagnostic (..), Phase (Lexical))
import MiniPython.Source (Located (..), SourcePos (..), eofPos)
import MiniPython.Token (LocatedToken, Token (..))
import Text.Read (readMaybe)

type Delimiters = [(Char, SourcePos)]

-- | Interrompe no primeiro erro; nao devolve uma lista parcial de tokens.
lexSource :: FilePath -> String -> Either Diagnostic [LocatedToken]
lexSource file = walk 1 [0] [] (SourcePos 1 1) [] . lines . normalizeNewlines
  where
    walk :: Int -> [Int] -> Delimiters -> SourcePos -> [LocatedToken]
         -> [String] -> Either Diagnostic [LocatedToken]
    walk _ levels brackets previous acc [] = case brackets of
      (opening, pos) : _ -> failure file pos (show opening ++ " was never closed")
      [] -> Right (reverse acc ++ replicate (length levels - 1)
              (Located previous TkDedent) ++ [Located eofPos TkEOF])
    walk line levels brackets previous acc (physical : remaining) =
      let (white, input) = span horizontalSpace physical
          column = foldl' advanceColumn 1 white
          blank = null input || "#" `isPrefixOf` input
      in if blank then walk (line + 1) levels brackets previous acc remaining
         else do
           (newLevels, layout) <- if null brackets
             then indentation file line column previous levels
             else Right (levels, [])
           (scanned, newBrackets, endColumn) <- scanLine file line column
             brackets (reverse layout ++ acc) input
           if null newBrackets
             then let end = SourcePos line endColumn
                  in walk (line + 1) newLevels [] end
                       (Located end TkNewline : scanned) remaining
             else walk (line + 1) newLevels newBrackets previous scanned remaining

-- DEDENT usa a posicao do NEWLINE anterior, como no exemplo do enunciado.
indentation :: FilePath -> Int -> Int -> SourcePos -> [Int]
            -> Either Diagnostic ([Int], [LocatedToken])
indentation file line column previous levels =
  let level = column - 1
      current = case levels of { x : _ -> x; [] -> 0 }
  in if level > current
     then Right (level : levels, [Located (SourcePos line column) TkIndent])
     else if level == current then Right (levels, [])
     else let (closed, rest) = span (> level) levels
          in case rest of
            x : _ | x == level -> Right (rest, replicate (length closed)
                                                       (Located previous TkDedent))
            _ -> failure file previous
                   ("nível de indentação inválido: " ++ show level
                     ++ " não está na pilha de indentação")

scanLine :: FilePath -> Int -> Int -> Delimiters -> [LocatedToken] -> String
         -> Either Diagnostic ([LocatedToken], Delimiters, Int)
scanLine _ _ column brackets acc [] = Right (acc, brackets, column)
scanLine file line column brackets acc input@(c : rest)
  | horizontalSpace c = scanLine file line (advanceColumn column c) brackets acc rest
  | c == '#' = Right (acc, brackets, foldl' advanceColumn column input)
  | identifierStart c =
      let (name, after) = span identifierPart input
      in emit (keyword name) (length name) after
  | digit c || (c == '.' && startsDigit rest) = do
      (token, size, after) <- number file pos input
      emit token size after
  | c == '\'' || c == '"' = do
      (value, size, after) <- stringLiteral file pos c rest
      emit (TkStrLit value) size after
  | otherwise = case find (\(symbol, _) -> symbol `isPrefixOf` input) symbols of
      Just (symbol, token) -> emit token (length symbol) (drop (length symbol) input)
      Nothing -> failure file pos ("caractere inválido: " ++ show c)
  where
    pos = SourcePos line column
    emit token size after = do
      newBrackets <- delimiters file pos token brackets
      let nextColumn = foldl' advanceColumn column (take size input)
      scanLine file line nextColumn newBrackets (Located pos token : acc) after

delimiters :: FilePath -> SourcePos -> Token -> Delimiters -> Either Diagnostic Delimiters
delimiters file pos token stack = case token of
  TkLParen -> Right (('(', pos) : stack)
  TkLBracket -> Right (('[', pos) : stack)
  TkRParen -> close '(' ')'
  TkRBracket -> close '[' ']'
  _ -> Right stack
  where
    close expected actual = case stack of
      (opening, _) : rest | opening == expected -> Right rest
      (opening, _) : _ -> failure file pos
        ("closing " ++ show actual ++ " does not match opening " ++ show opening)
      [] -> failure file pos ("unmatched " ++ show actual)

number :: FilePath -> SourcePos -> String -> Either Diagnostic (Token, Int, String)
number file pos input = do
  (mantissa, afterMantissa, decimal) <- case input of
    '.' : rest -> do
      (fraction, after) <- digits "invalid float literal" rest
      Right ('.' : fraction, after, True)
    _ -> do
      (whole, afterWhole) <- digits "invalid integer literal" input
      case afterWhole of
        '.' : rest -> do
          (fraction, after) <- digits ("literal float mal formado: '" ++ whole ++ "." ++ takeWhile (\c -> digit c || c == '_') rest ++ "'") rest
          Right (whole ++ "." ++ fraction, after, True)
        _ -> Right (whole, afterWhole, False)
  (exponentPart, after, exponential) <- case afterMantissa of
    e : rest | e == 'e' || e == 'E' -> do
      let (sign, unsigned) = case rest of
            s : xs | s == '+' || s == '-' -> ([s], xs)
            _ -> ([], rest)
      (exponentDigits, remaining) <- digits "invalid float literal" unsigned
      Right (e : sign ++ exponentDigits, remaining, True)
    _ -> Right ([], afterMantissa, False)
  if not (null after) && identifierStart (head after)
    then failure file pos "invalid numeric literal"
    else do
      let raw = mantissa ++ exponentPart
          cleaned = filter (/= '_') raw
          normalized = case cleaned of { '.' : xs -> "0." ++ xs; _ -> cleaned }
      token <- if decimal || exponential
        then case readMaybe normalized :: Maybe Double of
          Just value -> Right (TkFloatLit value)
          Nothing -> failure file pos "invalid float literal"
        else case readMaybe normalized :: Maybe Integer of
          Just value -> Right (TkIntLit value)
          Nothing -> failure file pos "invalid integer literal"
      Right (token, length raw, after)
  where
    digits message text =
      let (part, rest) = span (\c -> digit c || c == '_') text
          valid [] = False
          valid (x : xs) = digit x && tailDigits xs
          tailDigits [] = True
          tailDigits ('_' : x : xs) = digit x && tailDigits xs
          tailDigits (x : xs) = digit x && tailDigits xs
      in if valid part then Right (part, rest) else failure file pos message

stringLiteral :: FilePath -> SourcePos -> Char -> String
              -> Either Diagnostic (String, Int, String)
stringLiteral file start quote = loop [] 1
  where
    loop _ _ [] = failure file start "string não terminada"
    loop acc size (c : rest)
      | c == quote = Right (reverse acc, size + 1, rest)
      | c == '\\' = case rest of
          [] -> failure file start "string não terminada"
          escaped : after -> case lookup escaped escapes of
            Just value -> loop (value : acc) (size + 2) after
            Nothing -> failure file start ("invalid escape sequence: " ++ show ['\\', escaped])
      | otherwise = loop (c : acc) (size + 1) rest
    escapes = [('\\', '\\'), ('\'', '\''), ('"', '"'), ('n', '\n'), ('t', '\t'), ('r', '\r')]

keyword :: String -> Token
keyword name = case lookup name keywords of
  Just token -> token
  Nothing -> TkIdent name
  where
    keywords =
      [("and", TkAnd), ("break", TkBreak), ("bool", TkBoolKw), ("class", TkClass),
       ("continue", TkContinue), ("def", TkDef), ("elif", TkElif), ("else", TkElse),
       ("False", TkBoolLit False), ("float", TkFloatKw), ("for", TkFor), ("if", TkIf),
       ("in", TkIn), ("int", TkIntKw), ("lambda", TkLambda), ("None", TkNoneKw),
       ("not", TkNot), ("or", TkOr), ("pass", TkPass), ("return", TkReturn),
       ("self", TkSelf), ("str", TkStrKw), ("True", TkBoolLit True), ("while", TkWhile)]

-- Prefixos maiores devem preceder seus prefixos menores (// antes de / etc.).
symbols :: [(String, Token)]
symbols =
  [("//=", TkDSlashEq), ("**", TkDStar), ("//", TkDSlash), ("==", TkEqEq),
   ("!=", TkNeq), ("<=", TkLe), (">=", TkGe), ("+=", TkPlusEq), ("-=", TkMinusEq),
   ("*=", TkStarEq), ("/=", TkSlashEq), ("%=", TkPercentEq), ("->", TkArrow),
   ("+", TkPlus), ("-", TkMinus), ("*", TkStar), ("/", TkSlash), ("%", TkPercent),
   ("<", TkLt), (">", TkGt), ("=", TkAssign), ("(", TkLParen), (")", TkRParen),
   ("[", TkLBracket), ("]", TkRBracket), (",", TkComma), (":", TkColon), (".", TkDot)]

digit :: Char -> Bool
digit c = c >= '0' && c <= '9'

startsDigit :: String -> Bool
startsDigit (c : _) = digit c
startsDigit [] = False

identifierStart :: Char -> Bool
identifierStart c = c == '_' || (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')

identifierPart :: Char -> Bool
identifierPart c = identifierStart c || digit c

horizontalSpace :: Char -> Bool
horizontalSpace c = c == ' ' || c == '\t'

advanceColumn :: Int -> Char -> Int
advanceColumn column '\t' = ((column - 1) `div` 8 + 1) * 8 + 1
advanceColumn column _ = column + 1

normalizeNewlines :: String -> String
normalizeNewlines ('\r' : '\n' : rest) = '\n' : normalizeNewlines rest
normalizeNewlines ('\r' : rest) = '\n' : normalizeNewlines rest
normalizeNewlines (c : rest) = c : normalizeNewlines rest
normalizeNewlines [] = []

failure :: FilePath -> SourcePos -> String -> Either Diagnostic a
failure file pos message = Left (Diagnostic file pos Lexical Nothing message)
