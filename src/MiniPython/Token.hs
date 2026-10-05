module MiniPython.Token (Token (..), LocatedToken, renderToken, renderTokens) where

import MiniPython.Source (Located (..), eofPos, renderPos)


-- Integer preserva inteiros de precisao arbitraria.
data Token
  = TkIntLit Integer | TkFloatLit Double | TkStrLit String
  | TkBoolLit Bool | TkIdent String
  | TkAnd | TkBreak | TkBoolKw | TkClass | TkContinue | TkDef
  | TkElif | TkElse | TkFloatKw | TkFor | TkIf | TkIn | TkIntKw
  | TkLambda | TkNoneKw | TkNot | TkOr | TkPass | TkReturn | TkSelf
  | TkStrKw | TkWhile
  | TkIndent | TkDedent | TkNewline
  | TkPlus | TkMinus | TkStar | TkSlash | TkDSlash | TkPercent | TkDStar
  | TkEqEq | TkNeq | TkLt | TkLe | TkGt | TkGe | TkAssign
  | TkPlusEq | TkMinusEq | TkStarEq | TkSlashEq | TkDSlashEq | TkPercentEq
  | TkLParen | TkRParen | TkLBracket | TkRBracket
  | TkComma | TkColon | TkDot | TkArrow | TkEOF
  deriving (Eq, Ord, Show)

type LocatedToken = Located Token

-- | Show e permitido para tokens; nao sera usado para imprimir a AST.
renderToken :: LocatedToken -> String
renderToken (Located pos token) =
  renderPos (if token == TkEOF then eofPos else pos) ++ " " ++ show token

-- | O lexer devera produzir exatamente um EOF ao final da sequencia.
renderTokens :: [LocatedToken] -> String
renderTokens = unlines . map renderToken
