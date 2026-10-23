module MiniPython.ParserSupport (endPosition, tokenName, checkParameterTokens) where

import qualified Data.Set as Set
import MiniPython.Diagnostic
import MiniPython.Source (Located (..), SourcePos (..))
import MiniPython.Token (Token (..), LocatedToken)

endPosition :: String -> SourcePos
endPosition = go 1 1
  where
    go line column [] = SourcePos line column
    go line _ ('\r' : '\n' : xs) = go (line + 1) 1 xs
    go line _ ('\r' : xs) = go (line + 1) 1 xs
    go line _ ('\n' : xs) = go (line + 1) 1 xs
    go line column ('\t' : xs) = go line (((column - 1) `div` 8 + 1) * 8 + 1) xs
    go line column (_ : xs) = go line (column + 1) xs

tokenName :: Token -> String
tokenName token = case token of
  TkNewline -> "NEWLINE"
  TkIndent -> "INDENT"
  TkDedent -> "DEDENT"
  TkEOF -> "EOF"
  TkIdent name -> "'" ++ name ++ "'"
  TkIntLit n -> show n
  TkFloatLit n -> show n
  TkStrLit value -> show value
  TkBoolLit True -> "'True'"
  TkBoolLit False -> "'False'"
  _ -> case lookup token spellings of
    Just text -> "'" ++ text ++ "'"
    Nothing -> show token
  where
    spellings = [(TkAnd,"and"),(TkBreak,"break"),(TkBoolKw,"bool"),(TkClass,"class"),
      (TkContinue,"continue"),(TkDef,"def"),(TkElif,"elif"),(TkElse,"else"),
      (TkFloatKw,"float"),(TkFor,"for"),(TkIf,"if"),(TkIn,"in"),(TkIntKw,"int"),
      (TkLambda,"lambda"),(TkNoneKw,"None"),(TkNot,"not"),(TkOr,"or"),(TkPass,"pass"),
      (TkReturn,"return"),(TkSelf,"self"),(TkStrKw,"str"),(TkWhile,"while"),
      (TkIndent,"INDENT"),(TkDedent,"DEDENT"),(TkNewline,"NEWLINE"),(TkEOF,"EOF"),
      (TkPlus,"+"),(TkMinus,"-"),(TkStar,"*"),(TkSlash,"/"),(TkDSlash,"//"),
      (TkPercent,"%"),(TkDStar,"**"),(TkEqEq,"=="),(TkNeq,"!="),(TkLt,"<"),
      (TkLe,"<="),(TkGt,">"),(TkGe,">="),(TkAssign,"="),(TkPlusEq,"+="),
      (TkMinusEq,"-="),(TkStarEq,"*="),(TkSlashEq,"/="),(TkDSlashEq,"//="),
      (TkPercentEq,"%="),(TkLParen,"("),(TkRParen,")"),(TkLBracket,"["),
      (TkRBracket,"]"),(TkComma,","),(TkColon,":"),(TkDot,"."),(TkArrow,"->")]


-- Executado apos reconhecimento bem-sucedido. Apenas verifica unicidade;
-- nao reconhece comandos/expressoes nem consulta outro parser.
checkParameterTokens :: FilePath -> [LocatedToken] -> Either Diagnostic ()
checkParameterTokens file = walk
  where
    walk [] = Right ()
    walk (Located _ TkDef : _ : Located _ TkLParen : rest) = collect "function_def" TkRParen (0 :: Int) True [] rest
    walk (Located _ TkLambda : rest) = collect "lambda_expr" TkColon (0 :: Int) True [] rest
    walk (_ : rest) = walk rest
    collect _ _ _ _ _ [] = Right ()
    collect rule close depth wantName names (Located pos tok : rest)
      | depth == 0 && tok == close = do
          unique rule pos Set.empty (reverse names)
          walk rest
      | depth == 0 && tok == TkComma = collect rule close depth True names rest
      | wantName && depth == 0 = case tok of
          TkIdent name -> collect rule close depth False (name : names) rest
          TkSelf -> collect "method" close depth False ("self" : names) rest
          _ -> collect rule close depth False names rest
      | tok `elem` [TkLParen, TkLBracket] = collect rule close (depth + 1) False names rest
      | tok `elem` [TkRParen, TkRBracket] = collect rule close (depth - 1) False names rest
      | otherwise = collect rule close depth False names rest
    unique _ _ _ [] = Right ()
    unique rule pos seen (name : rest)
      | Set.member name seen = Left (Diagnostic file pos Syntactic (Just rule)
          ("duplicate parameter: '" ++ name ++ "'"))
      | otherwise = unique rule pos (Set.insert name seen) rest
