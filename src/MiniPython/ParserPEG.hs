{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}
-- | PEG independente do parser RD, gerada por typed-peg.
module MiniPython.ParserPEG (parsePEG, parseTokensPEG) where

import Data.List.NonEmpty (NonEmpty (..))
import MiniPython.AST
import MiniPython.Context (validateContext)
import MiniPython.Diagnostic
import MiniPython.Lexer (lexSource)
import MiniPython.ParserSupport (endPosition, checkParameterTokens)
import MiniPython.PEGInput
import MiniPython.PEGTrace (traceFailure)
import MiniPython.Source (Located (..), SourcePos (..))
import MiniPython.Token
import qualified PEG
import PEG.QQ (pegGrammar)

-- Acoes puras: constroem a mesma AST localizada dos outros analisadores.
located :: Located a -> b -> Located b
located value = Located (location value)

makeProgram :: [TopLevel] -> Program
makeProgram [] = Located (SourcePos 1 1) (Program [])
makeProgram items@(first : _) = located first (Program items)

asTop :: Stmt -> TopLevel
asTop value = located value $ case locatedValue value of
  SClass definition -> TopClass definition
  _ -> TopStatement value

nameOf :: LocatedToken -> Name
nameOf t = located t $ case locatedValue t of
  TkIdent name -> name
  TkSelf -> "self"
  _ -> error "ParserPEG: expected identifier token"

literal :: LocatedToken -> Expr
literal t = located t $ case locatedValue t of
  TkIntLit n -> EInt n
  TkFloatLit n -> EFloat n
  TkStrLit s -> EString s
  TkBoolLit b -> EBool b
  _ -> error "ParserPEG: expected literal token"

data Member = Index Expr | FieldName Name
data Suffix = Call [Expr] | Access Member

applyStep :: Suffix -> Expr -> Expr
applyStep step base = located base $ case step of
  Call args -> ECall base args
  Access (Index index) -> EIndex base index
  Access (FieldName name) -> EField base name

targetAccess :: Member -> Expr -> Target
targetAccess member base = located base $ case member of
  Index index -> TargetIndex base index
  FieldName name -> TargetField base name

applySuffixes :: Expr -> [Suffix] -> Expr
applySuffixes = foldl (flip applyStep)

binary :: Expr -> Located BinaryOp -> Expr -> Expr
binary left op right = located left (EBinary op left right)

binaryChain :: Expr -> [(Located BinaryOp, Expr)] -> Expr
binaryChain = foldl (\left (op, right) -> binary left op right)

powerTail :: Expr -> Maybe (Located BinaryOp, Expr) -> Expr
powerTail base Nothing = base
powerTail base (Just (op, right)) = binary base op right

conditionalTail :: Expr -> Maybe (Expr, Expr) -> Expr
conditionalTail base Nothing = base
conditionalTail base (Just (condition, other)) = located base (EConditional base condition other)

compareChain :: Expr -> [(Located CompareOp, Expr)] -> Expr
compareChain first [] = first
compareChain first (one : rest) = located first (ECompare first (part one :| map part rest))
  where part (op, value) = located op (Comparison (locatedValue op) value)

-- Lambda vem antes de atom e consome expr inteira. A escolha PEG e gulosa:
-- os operadores seguintes ficam no corpo; so parenteses reabrem os sufixos.
-- Isso implementa as familias abertas/fechadas da BNF sem duplica-las.
[pegGrammar|
  %name miniPythonPEG
  %stream String
  %param table :: TokenTable
  %start program

  program :: Program <- items:topItem* tEOF !. { makeProgram items }
  topItem :: TopLevel <- s:stmt { asTop s }
  stmt :: Stmt <- s:ifStmt { s } / s:whileStmt { s } / s:forStmt { s }
               / f:functionDef { located f (SFunction f) }
               / c:classDef { located c (SClass c) }
               / s:simple tNewline { s }
  block :: Block <- tNewline p:tIndent first:stmt rest:stmt* tDedent
                   { located p (first :| rest) }
  simple :: Stmt <- s:annotated { s } / s:assignment { s } / s:augmented { s }
                 / p:tReturn e:expr? { located p (SReturn e) }
                 / p:tBreak { located p SBreak }
                 / p:tContinue { located p SContinue }
                 / p:tPass { located p SPass }
                 / e:expr { located e (SExpr e) }
  annotated :: Stmt <- n:identifier tColon ty:typeExpr tAssign e:expr
                      { located n (SAnnAssign n ty e) }
  assignment :: Stmt <- lhs:target tAssign rhs:expr { located lhs (SAssign lhs rhs) }
  augmented :: Stmt <- lhs:target op:augOp rhs:expr { located lhs (SAugAssign lhs op rhs) }
  target :: Target <- base:atom remaining:targetSuffix { remaining base }
                    / p:tLParen inner:target tRParen { located p (locatedValue inner) }
                    / n:identifier { located n (TargetName n) }
  targetSuffix :: (Expr -> Target) <- s:suffix remaining:targetSuffix { remaining . applyStep s }
                                    / a:member { targetAccess a }
  augOp :: Located AugOp <- p:tPlusEq { located p AugAdd }
                         / p:tMinusEq { located p AugSubtract }
                         / p:tStarEq { located p AugMultiply }
                         / p:tSlashEq { located p AugDivide }
                         / p:tDSlashEq { located p AugFloorDivide }
                         / p:tPercentEq { located p AugModulo }
  ifStmt :: Stmt <- p:tIf cond:expr tColon body:block rest:elifPart* other:elsePart?
                   { located p (SIf (located p (Branch cond body) :| rest) other) }
  elifPart :: Branch <- p:tElif cond:expr tColon body:block { located p (Branch cond body) }
  elsePart :: Block <- tElse tColon b:block { b }
  whileStmt :: Stmt <- p:tWhile cond:expr tColon body:block { located p (SWhile cond body) }
  forStmt :: Stmt <- p:tFor n:identifier tIn e:expr tColon body:block { located p (SFor n e body) }
  functionDef :: FunctionDef <- p:tDef n:identifier tLParen ps:parameters tRParen rt:returnType? tColon body:block
                               { located p (Function n ps rt body) }
  parameters :: [Parameter] <- p:parameter rest:(tComma q:parameter { q })* tComma? { p : rest }
                            / { [] }
  parameter :: Parameter <- n:identifier ty:annotation? { located n (Parameter n ty) }
  annotation :: Type <- tColon ty:typeExpr { ty }
  returnType :: Type <- tArrow ty:typeExpr { ty }
  classDef :: ClassDef <- p:tClass n:className parent:superclass tColon tNewline tIndent body:classBody tDedent
                         { located p (Class n parent body) }
  superclass :: Maybe Name <- tLParen n:className? tRParen { n } / { Nothing }
  classBody :: ClassBody <- f:field fs:field* ms:method* { located f (ClassFields (f :| fs) ms) }
                         / m:method ms:method* { located m (ClassMethods (m :| ms)) }
                         / p:tPass tNewline { located p ClassPass }
  field :: FieldDef <- n:identifier tColon ty:typeExpr tNewline { located n (Field n ty) }
  method :: MethodDef <- p:tDef n:identifier tLParen self:tSelf ps:methodParameters tRParen rt:returnType? tColon body:block
                        { located p (Method n (nameOf self) ps rt body) }
  methodParameters :: [Parameter] <- tComma ps:parameters { ps } / { [] }
  typeExpr :: Type <- p:tIntKw { located p TInt } / p:tFloatKw { located p TFloat }
                   / p:tBoolKw { located p TBool } / p:tStrKw { located p TStr }
                   / p:tNoneKw { located p TNone }
                   / p:tListName tLBracket ty:typeExpr tRBracket { located p (TList ty) }
                   / n:className { located n (TClass n) }
                   / p:tTypeVar { located p (TVariable (nameOf p)) }
                   / p:tLParen ts:types tRParen tArrow rt:typeExpr { located p (TFunction ts rt) }
  types :: [Type] <- ty:typeExpr rest:(tComma next:typeExpr { next })* tComma? { ty : rest } / { [] }
  expr :: Expr <- first:orExpr remaining:(tIf c:orExpr tElse other:expr { (c, other) })?
                 { conditionalTail first remaining }
  orExpr :: Expr <- first:andExpr remaining:(p:tOr e:andExpr { (located p Or, e) })* { binaryChain first remaining }
  andExpr :: Expr <- first:notExpr remaining:(p:tAnd e:notExpr { (located p And, e) })* { binaryChain first remaining }
  notExpr :: Expr <- p:tNot e:notExpr { located p (EUnary (located p Not) e) }
                  / e:comparison { e }
  comparison :: Expr <- first:sumExpr remaining:(op:compareOp e:sumExpr { (op, e) })* { compareChain first remaining }
  compareOp :: Located CompareOp <- p:tEqEq { located p Equal } / p:tNeq { located p NotEqual }
                                 / p:tLt { located p Less } / p:tLe { located p LessEqual }
                                 / p:tGt { located p Greater } / p:tGe { located p GreaterEqual }
  sumExpr :: Expr <- first:productExpr remaining:(op:addOp e:productExpr { (op, e) })* { binaryChain first remaining }
  addOp :: Located BinaryOp <- p:tPlus { located p Add } / p:tMinus { located p Subtract }
  productExpr :: Expr <- first:powerExpr remaining:(op:mulOp e:powerExpr { (op, e) })* { binaryChain first remaining }
  mulOp :: Located BinaryOp <- p:tStar { located p Multiply } / p:tSlash { located p Divide }
                            / p:tDSlash { located p FloorDivide } / p:tPercent { located p Modulo }
  powerExpr :: Expr <- first:unaryExpr remaining:(p:tDStar e:powerExpr { (located p Power, e) })? { powerTail first remaining }
  unaryExpr :: Expr <- p:tPlus e:unaryExpr { located p (EUnary (located p Positive) e) }
                    / p:tMinus e:unaryExpr { located p (EUnary (located p Negative) e) }
                    / e:primary { e }
  primary :: Expr <- e:lambdaExpr { e } / base:atom steps:suffix* { applySuffixes base steps }
  atom :: Expr <- t:tIntLit { literal t } / t:tFloatLit { literal t }
               / t:tStrLit { literal t } / t:tBoolLit { literal t }
               / p:tNoneKw { located p ENone } / n:identifier { located n (EName n) }
               / p:tSelf { located p ESelf } / e:conversion { e }
               / p:tLParen e:expr tRParen { located p (locatedValue e) }
               / p:tLBracket es:arguments tRBracket { located p (EList es) }
  conversion :: Expr <- p:tIntKw { located p (EConversion ToInt) }
                     / p:tFloatKw { located p (EConversion ToFloat) }
                     / p:tStrKw { located p (EConversion ToStr) }
                     / p:tBoolKw { located p (EConversion ToBool) }
  suffix :: Suffix <- tLParen es:arguments tRParen { Call es } / a:member { Access a }
  member :: Member <- tDot n:identifier { FieldName n } / tLBracket e:expr tRBracket { Index e }
  arguments :: [Expr] <- e:expr rest:(tComma next:expr { next })* tComma? { e : rest } / { [] }
  lambdaExpr :: Expr <- p:tLambda ns:lambdaParameters tColon body:expr { located p (ELambda ns body) }
  lambdaParameters :: [Name] <- n:identifier rest:(tComma next:identifier { next })* tComma? { n : rest } / { [] }
  identifier :: Name <- p:(a:tClassName { a } / a:tTypeVar { a } / a:tListName { a } / a:tIdent { a }) { nameOf p }
  className :: Name <- p:tClassName { nameOf p }
  index :: Int <- digits:[0-9]+ ';' { read digits }
  tIntLit :: LocatedToken <- 'Ā' i:index { tokenAt table i }
  tFloatLit :: LocatedToken <- 'ā' i:index { tokenAt table i }
  tStrLit :: LocatedToken <- 'Ă' i:index { tokenAt table i }
  tBoolLit :: LocatedToken <- 'ă' i:index { tokenAt table i }
  tClassName :: LocatedToken <- 'Ą' i:index { tokenAt table i }
  tTypeVar :: LocatedToken <- 'ą' i:index { tokenAt table i }
  tListName :: LocatedToken <- 'Ć' i:index { tokenAt table i }
  tIdent :: LocatedToken <- 'ć' i:index { tokenAt table i }
  tAnd :: LocatedToken <- 'Ĉ' i:index { tokenAt table i }
  tBreak :: LocatedToken <- 'ĉ' i:index { tokenAt table i }
  tBoolKw :: LocatedToken <- 'Ċ' i:index { tokenAt table i }
  tClass :: LocatedToken <- 'ċ' i:index { tokenAt table i }
  tContinue :: LocatedToken <- 'Č' i:index { tokenAt table i }
  tDef :: LocatedToken <- 'č' i:index { tokenAt table i }
  tElif :: LocatedToken <- 'Ď' i:index { tokenAt table i }
  tElse :: LocatedToken <- 'ď' i:index { tokenAt table i }
  tFloatKw :: LocatedToken <- 'Đ' i:index { tokenAt table i }
  tFor :: LocatedToken <- 'đ' i:index { tokenAt table i }
  tIf :: LocatedToken <- 'Ē' i:index { tokenAt table i }
  tIn :: LocatedToken <- 'ē' i:index { tokenAt table i }
  tIntKw :: LocatedToken <- 'Ĕ' i:index { tokenAt table i }
  tLambda :: LocatedToken <- 'ĕ' i:index { tokenAt table i }
  tNoneKw :: LocatedToken <- 'Ė' i:index { tokenAt table i }
  tNot :: LocatedToken <- 'ė' i:index { tokenAt table i }
  tOr :: LocatedToken <- 'Ę' i:index { tokenAt table i }
  tPass :: LocatedToken <- 'ę' i:index { tokenAt table i }
  tReturn :: LocatedToken <- 'Ě' i:index { tokenAt table i }
  tSelf :: LocatedToken <- 'ě' i:index { tokenAt table i }
  tStrKw :: LocatedToken <- 'Ĝ' i:index { tokenAt table i }
  tWhile :: LocatedToken <- 'ĝ' i:index { tokenAt table i }
  tIndent :: LocatedToken <- 'Ğ' i:index { tokenAt table i }
  tDedent :: LocatedToken <- 'ğ' i:index { tokenAt table i }
  tNewline :: LocatedToken <- 'Ġ' i:index { tokenAt table i }
  tPlus :: LocatedToken <- 'ġ' i:index { tokenAt table i }
  tMinus :: LocatedToken <- 'Ģ' i:index { tokenAt table i }
  tStar :: LocatedToken <- 'ģ' i:index { tokenAt table i }
  tSlash :: LocatedToken <- 'Ĥ' i:index { tokenAt table i }
  tDSlash :: LocatedToken <- 'ĥ' i:index { tokenAt table i }
  tPercent :: LocatedToken <- 'Ħ' i:index { tokenAt table i }
  tDStar :: LocatedToken <- 'ħ' i:index { tokenAt table i }
  tEqEq :: LocatedToken <- 'Ĩ' i:index { tokenAt table i }
  tNeq :: LocatedToken <- 'ĩ' i:index { tokenAt table i }
  tLt :: LocatedToken <- 'Ī' i:index { tokenAt table i }
  tLe :: LocatedToken <- 'ī' i:index { tokenAt table i }
  tGt :: LocatedToken <- 'Ĭ' i:index { tokenAt table i }
  tGe :: LocatedToken <- 'ĭ' i:index { tokenAt table i }
  tAssign :: LocatedToken <- 'Į' i:index { tokenAt table i }
  tPlusEq :: LocatedToken <- 'į' i:index { tokenAt table i }
  tMinusEq :: LocatedToken <- 'İ' i:index { tokenAt table i }
  tStarEq :: LocatedToken <- 'ı' i:index { tokenAt table i }
  tSlashEq :: LocatedToken <- 'Ĳ' i:index { tokenAt table i }
  tDSlashEq :: LocatedToken <- 'ĳ' i:index { tokenAt table i }
  tPercentEq :: LocatedToken <- 'Ĵ' i:index { tokenAt table i }
  tLParen :: LocatedToken <- 'ĵ' i:index { tokenAt table i }
  tRParen :: LocatedToken <- 'Ķ' i:index { tokenAt table i }
  tLBracket :: LocatedToken <- 'ķ' i:index { tokenAt table i }
  tRBracket :: LocatedToken <- 'ĸ' i:index { tokenAt table i }
  tComma :: LocatedToken <- 'Ĺ' i:index { tokenAt table i }
  tColon :: LocatedToken <- 'ĺ' i:index { tokenAt table i }
  tDot :: LocatedToken <- 'Ļ' i:index { tokenAt table i }
  tArrow :: LocatedToken <- 'ļ' i:index { tokenAt table i }
  tEOF :: LocatedToken <- 'Ľ' i:index { tokenAt table i }
|]

parsePEG :: FilePath -> String -> Either Diagnostic Program
parsePEG file source = lexSource file source >>= parseTokensPEG file (endPosition source)

parseTokensPEG :: FilePath -> SourcePos -> [LocatedToken] -> Either Diagnostic Program
parseTokensPEG file end tokens =
  let (input, table, offsets) = encodeTokens end tokens
      grammar = miniPythonPEG table
  in case PEG.parse grammar input of
    PEG.OK tree _ [] -> do
      checkParameterTokens file tokens
      validateContext file tree
      pure tree
    _ ->
      let (offset, labels) = traceFailure grammar input
          unexpected = tokenAtOffset end offsets offset
          rule = case labels of { first : _ -> first; [] -> "program" }
      in Left (Diagnostic file (location unexpected) Syntactic (Just rule)
           (failureMessage labels (locatedValue unexpected)))
