-- | Ponte sem perda: cada token vira uma categoria e seu indice na tabela.
-- O PEG reconhece a estrutura; valores e posicoes continuam sendo os do lexer.
module MiniPython.PEGInput
  ( TokenTable, encodeTokens, tokenAt, tokenAtOffset, failureMessage ) where

import Data.Char (chr)
import Data.List (elemIndex, find)
import qualified Data.IntMap.Strict as IM
import MiniPython.Source (Located (..), SourcePos)
import MiniPython.Token
import MiniPython.ParserSupport (tokenName)

type TokenTable = IM.IntMap LocatedToken

encodeTokens :: SourcePos -> [LocatedToken] -> (String, TokenTable, TokenTable)
encodeTokens end tokens = (concat pieces, IM.fromList indexed, IM.fromList offsets)
  where
    indexed = zip [0..] [if locatedValue t == TkEOF then Located end TkEOF else t | t <- tokens]
    pieces = [code (kind (locatedValue t)) : show i ++ ";" | (i, t) <- indexed]
    starts = scanl (+) 0 (map length pieces)
    offsets = zip starts (map snd indexed)
    code name = case elemIndex name kinds of
      Just i -> chr (256 + i)
      Nothing -> error "PEGInput: unmapped token category"

tokenAt :: TokenTable -> Int -> LocatedToken
tokenAt table index = table IM.! index

tokenAtOffset :: SourcePos -> TokenTable -> Int -> LocatedToken
tokenAtOffset end table offset = maybe (Located end TkEOF) snd (IM.lookupLE offset table)

kind :: Token -> String
kind token = case token of
  TkIntLit _ -> "IntLit"
  TkFloatLit _ -> "FloatLit"
  TkStrLit _ -> "StrLit"
  TkBoolLit _ -> "BoolLit"
  TkIdent "list" -> "ListName"
  TkIdent name@(c : _)
    | c >= 'A' && c <= 'Z' -> "ClassName"
    | c >= 'a' && c <= 'z' && all (\x -> x < 'A' || x > 'Z') name -> "TypeVar"
  TkIdent _ -> "Ident"
  _ -> drop 2 (show token)

kinds :: [String]
kinds = ["IntLit", "FloatLit", "StrLit", "BoolLit", "ClassName", "TypeVar", "ListName", "Ident", "And", "Break", "BoolKw", "Class", "Continue", "Def", "Elif", "Else", "FloatKw", "For", "If", "In", "IntKw", "Lambda", "NoneKw", "Not", "Or", "Pass", "Return", "Self", "StrKw", "While", "Indent", "Dedent", "Newline", "Plus", "Minus", "Star", "Slash", "DSlash", "Percent", "DStar", "EqEq", "Neq", "Lt", "Le", "Gt", "Ge", "Assign", "PlusEq", "MinusEq", "StarEq", "SlashEq", "DSlashEq", "PercentEq", "LParen", "RParen", "LBracket", "RBracket", "Comma", "Colon", "Dot", "Arrow", "EOF"]

failureMessage :: [String] -> Token -> String
failureMessage labels actual = "expected " ++ description ++ ", got " ++ tokenName actual
  where
    description
      | "atom" `elem` labels = "expression"
      | "typeExpr" `elem` labels = "type"
      | "tIndent" `elem` labels = "INDENT (indented block)"
      | "tColon" `elem` labels = "':'"
      | otherwise = maybe "expression" snd (find (\(name, _) -> name `elem` labels) expectedNames)
    expectedNames = [("identifier", "identifier"), ("tClassName", "class name"),
                     ("tTypeVar", "type variable")]
                    ++ [("t" ++ kind t, tokenName t) | t <- fixedTokens]

fixedTokens :: [Token]
fixedTokens = [TkAnd, TkBreak, TkBoolKw, TkClass, TkContinue, TkDef, TkElif, TkElse, TkFloatKw, TkFor, TkIf, TkIn, TkIntKw, TkLambda, TkNoneKw, TkNot, TkOr, TkPass, TkReturn, TkSelf, TkStrKw, TkWhile, TkIndent, TkDedent, TkNewline, TkPlus, TkMinus, TkStar, TkSlash, TkDSlash, TkPercent, TkDStar, TkEqEq, TkNeq, TkLt, TkLe, TkGt, TkGe, TkAssign, TkPlusEq, TkMinusEq, TkStarEq, TkSlashEq, TkDSlashEq, TkPercentEq, TkLParen, TkRParen, TkLBracket, TkRBracket, TkComma, TkColon, TkDot, TkArrow, TkEOF]

