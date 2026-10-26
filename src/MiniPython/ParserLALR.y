{
-- Gerado pelo Happy durante o build. Expressoes usam precedencias, nao niveis.
module MiniPython.ParserLALR (parseLALR, parseTokensLALR) where

import Data.List.NonEmpty (NonEmpty (..))
import MiniPython.AST
import MiniPython.Context (validateContext)
import MiniPython.Diagnostic
import MiniPython.Lexer (lexSource)
import MiniPython.ParserSupport (endPosition, tokenName, checkParameterTokens)
import MiniPython.Source (Located (..), SourcePos (..))
import MiniPython.Token
}

%name happyProgram program
%tokentype { LocatedToken }
%monad { Either ParseFailure }
%error { parseError }
%errorhandlertype explist
%expect 0
%token
  integer { Located _ (TkIntLit _) }
  float { Located _ (TkFloatLit _) }
  string { Located _ (TkStrLit _) }
  boolean { Located _ (TkBoolLit _) }
  ident { Located _ (TkIdent _) }
  and { Located _ TkAnd }
  break { Located _ TkBreak }
  bool { Located _ TkBoolKw }
  class { Located _ TkClass }
  continue { Located _ TkContinue }
  def { Located _ TkDef }
  elif { Located _ TkElif }
  else { Located _ TkElse }
  floatkw { Located _ TkFloatKw }
  for { Located _ TkFor }
  if { Located _ TkIf }
  in { Located _ TkIn }
  int { Located _ TkIntKw }
  lambda { Located _ TkLambda }
  none { Located _ TkNoneKw }
  not { Located _ TkNot }
  or { Located _ TkOr }
  pass { Located _ TkPass }
  return { Located _ TkReturn }
  self { Located _ TkSelf }
  str { Located _ TkStrKw }
  while { Located _ TkWhile }
  indent { Located _ TkIndent }
  dedent { Located _ TkDedent }
  newline { Located _ TkNewline }
  '+' { Located _ TkPlus }
  '-' { Located _ TkMinus }
  '*' { Located _ TkStar }
  '/' { Located _ TkSlash }
  '//' { Located _ TkDSlash }
  '%' { Located _ TkPercent }
  '**' { Located _ TkDStar }
  '==' { Located _ TkEqEq }
  '!=' { Located _ TkNeq }
  '<' { Located _ TkLt }
  '<=' { Located _ TkLe }
  '>' { Located _ TkGt }
  '>=' { Located _ TkGe }
  '=' { Located _ TkAssign }
  '+=' { Located _ TkPlusEq }
  '-=' { Located _ TkMinusEq }
  '*=' { Located _ TkStarEq }
  '/=' { Located _ TkSlashEq }
  '//=' { Located _ TkDSlashEq }
  '%=' { Located _ TkPercentEq }
  '(' { Located _ TkLParen }
  ')' { Located _ TkRParen }
  '[' { Located _ TkLBracket }
  ']' { Located _ TkRBracket }
  ',' { Located _ TkComma }
  ':' { Located _ TkColon }
  '.' { Located _ TkDot }
  '->' { Located _ TkArrow }
  eof { Located _ TkEOF }

-- Da menor para a maior precedencia. Lambda absorve o corpo inteiro.
%right lambda
%right if else
%left or
%left and
%right not
%left '==' '!=' '<' '<=' '>' '>='
%left '+' '-'
%left '*' '/' '//' '%'
%right '**'
%nonassoc UPLUS UMINUS
%left '(' '[' '.'

%%

program :: { Program }
  : tops eof { makeProgram $1 }
tops :: { [TopLevel] }
  : {- empty -} { [] }
  | top tops { $1 : $2 }
top :: { TopLevel }
  : stmt { asTop $1 }
stmt :: { Stmt }
  : simple newline { $1 }
  | if expr ':' block elifs otherwise
      { at $1 (SIf (at $1 (Branch (tree $2) $4) :| $5) $6) }
  | while expr ':' block { at $1 (SWhile (tree $2) $4) }
  | for name in expr ':' block { at $1 (SFor $2 (tree $4) $6) }
  | functionDef { at $1 (SFunction $1) }
  | classDef { at $1 (SClass $1) }
block :: { Block }
  : newline indent stmt stmts dedent { at $2 ($3 :| $4) }
stmts :: { [Stmt] }
  : {- empty -} { [] }
  | stmt stmts { $1 : $2 }
elifs :: { [Branch] }
  : {- empty -} { [] }
  | elif expr ':' block elifs { at $1 (Branch (tree $2) $4) : $5 }
otherwise :: { Maybe Block }
  : {- empty -} { Nothing }
  | else ':' block { Just $3 }
simple :: { Stmt }
  : expr { at (tree $1) (SExpr (tree $1)) }
  | expr '=' expr {% assignment $1 $3 }
  | expr augOp expr {% augmented $1 $2 $3 }
  | expr ':' type '=' expr {% annotated $1 $3 $5 }
  | return maybeExpr { at $1 (SReturn $2) }
  | break { at $1 SBreak }
  | continue { at $1 SContinue }
  | pass { at $1 SPass }
maybeExpr :: { Maybe Expr }
  : {- empty -} { Nothing }
  | expr { Just (tree $1) }
augOp :: { Located AugOp }
  : '+=' { at $1 AugAdd }
  | '-=' { at $1 AugSubtract }
  | '*=' { at $1 AugMultiply }
  | '/=' { at $1 AugDivide }
  | '//=' { at $1 AugFloorDivide }
  | '%=' { at $1 AugModulo }
functionDef :: { FunctionDef }
  : def name '(' parameters ')' returnType ':' block
      { at $1 (Function $2 $4 $6 $8) }
parameters :: { [Parameter] }
  : {- empty -} { [] }
  | parameter parameterTail { $1 : $2 }
parameterTail :: { [Parameter] }
  : {- empty -} { [] }
  | ',' parameters { $2 }
parameter :: { Parameter }
  : name annotation { at $1 (Parameter $1 $2) }
annotation :: { Maybe Type }
  : {- empty -} { Nothing }
  | ':' type { Just $2 }
returnType :: { Maybe Type }
  : {- empty -} { Nothing }
  | '->' type { Just $2 }
classDef :: { ClassDef }
  : class className superclass ':' newline indent classBody dedent
      { at $1 (Class $2 $3 $7) }
className :: { Name }
  : name {% requireClass $1 }
superclass :: { Maybe Name }
  : {- empty -} { Nothing }
  | '(' ')' { Nothing }
  | '(' className ')' { Just $2 }
classBody :: { ClassBody }
  : pass newline { at $1 ClassPass }
  | field fields methods { at $1 (ClassFields ($1 :| $2) $3) }
  | method methods { at $1 (ClassMethods ($1 :| $2)) }
fields :: { [FieldDef] }
  : {- empty -} { [] }
  | field fields { $1 : $2 }
field :: { FieldDef }
  : name ':' type newline { at $1 (Field $1 $3) }
methods :: { [MethodDef] }
  : {- empty -} { [] }
  | method methods { $1 : $2 }
method :: { MethodDef }
  : def name '(' self methodParameters ')' returnType ':' block
      { at $1 (Method $2 (at $4 "self") $5 $7 $9) }
methodParameters :: { [Parameter] }
  : {- empty -} { [] }
  | ',' parameters { $2 }
type :: { Type }
  : int { at $1 TInt }
  | floatkw { at $1 TFloat }
  | bool { at $1 TBool }
  | str { at $1 TStr }
  | none { at $1 TNone }
  | name {% namedType $1 }
  | name '[' type ']' {% listType $1 $3 }
  | '(' types ')' '->' type { at $1 (TFunction $2 $5) }
types :: { [Type] }
  : {- empty -} { [] }
  | type typeTail { $1 : $2 }
typeTail :: { [Type] }
  : {- empty -} { [] }
  | ',' types { $2 }

-- Um unico nao-terminal para todos os operadores.
expr :: { ParsedExpr }
  : atom { $1 }
  | expr '+' expr {% binary 7 Add $1 $2 $3 }
  | expr '-' expr {% binary 7 Subtract $1 $2 $3 }
  | expr '*' expr {% binary 8 Multiply $1 $2 $3 }
  | expr '/' expr {% binary 8 Divide $1 $2 $3 }
  | expr '//' expr {% binary 8 FloorDivide $1 $2 $3 }
  | expr '%' expr {% binary 8 Modulo $1 $2 $3 }
  | expr '**' expr {% binary 9 Power $1 $2 $3 }
  | expr and expr {% binary 4 And $1 $2 $3 }
  | expr or expr {% binary 3 Or $1 $2 $3 }
  | '+' expr %prec UPLUS {% unary 10 Positive $1 $2 }
  | '-' expr %prec UMINUS {% unary 10 Negative $1 $2 }
  | not expr {% unary 5 Not $1 $2 }
  | expr '==' expr {% comparison Equal $1 $2 $3 }
  | expr '!=' expr {% comparison NotEqual $1 $2 $3 }
  | expr '<' expr {% comparison Less $1 $2 $3 }
  | expr '<=' expr {% comparison LessEqual $1 $2 $3 }
  | expr '>' expr {% comparison Greater $1 $2 $3 }
  | expr '>=' expr {% comparison GreaterEqual $1 $2 $3 }
  | expr if expr else expr %prec if {% conditional $1 $3 $5 }
  | lambda names ':' expr %prec lambda { primary (at $1 (ELambda $2 (tree $4))) }
  | expr '(' arguments ')' %prec '(' {% suffix $1 (ECall (tree $1) $3) }
  | expr '[' expr ']' %prec '[' {% suffix $1 (EIndex (tree $1) (tree $3)) }
  | expr '.' name {% suffix $1 (EField (tree $1) $3) }
atom :: { ParsedExpr }
  : integer { literal $1 }
  | float { literal $1 }
  | string { literal $1 }
  | boolean { literal $1 }
  | none { primary (at $1 ENone) }
  | name { primary (at $1 (EName $1)) }
  | self { primary (at $1 ESelf) }
  | int { primary (at $1 (EConversion ToInt)) }
  | floatkw { primary (at $1 (EConversion ToFloat)) }
  | str { primary (at $1 (EConversion ToStr)) }
  | bool { primary (at $1 (EConversion ToBool)) }
  | '(' expr ')' { grouped $1 $2 }
  | '[' arguments ']' { primary (at $1 (EList $2)) }
arguments :: { [Expr] }
  : {- empty -} { [] }
  | expr argumentTail { tree $1 : $2 }
argumentTail :: { [Expr] }
  : {- empty -} { [] }
  | ',' arguments { $2 }
names :: { [Name] }
  : {- empty -} { [] }
  | name nameTail { $1 : $2 }
nameTail :: { [Name] }
  : {- empty -} { [] }
  | ',' names { $2 }
name :: { Name }
  : ident { nameOf $1 }

{
-- Informacao sintatica temporaria: parenteses encerram cadeias de comparacao
-- e permitem expressoes de menor precedencia em qualquer posicao de operando.
data ParsedExpr = ParsedExpr { tree :: Expr, binding :: Int, parenthesized :: Bool }
data ParseFailure = ParseFailure SourcePos String String

at :: Located a -> b -> Located b
at value = Located (location value)

primary :: Expr -> ParsedExpr
primary value = ParsedExpr value 11 False

grouped :: LocatedToken -> ParsedExpr -> ParsedExpr
grouped opening value = ParsedExpr (at opening (locatedValue (tree value))) 11 True

makeProgram :: [TopLevel] -> Program
makeProgram [] = Located (SourcePos 1 1) (Program [])
makeProgram items@(first : _) = at first (Program items)

asTop :: Stmt -> TopLevel
asTop value = at value $ case locatedValue value of
  SClass definition -> TopClass definition
  _ -> TopStatement value

nameOf :: LocatedToken -> Name
nameOf t = case locatedValue t of
  TkIdent value -> at t value
  _ -> error "ParserLALR: expected identifier token"

literal :: LocatedToken -> ParsedExpr
literal t = primary (at t node)
  where node = case locatedValue t of
          TkIntLit n -> EInt n
          TkFloatLit n -> EFloat n
          TkStrLit s -> EString s
          TkBoolLit b -> EBool b
          _ -> error "ParserLALR: expected literal token"

failure :: Located a -> String -> String -> Either ParseFailure b
failure value rule message = Left (ParseFailure (location value) rule message)

-- Precedencia decide agrupamento, mas sozinha nao proibe a + not b.
-- Estas verificacoes preservam as posicoes de operandos admitidas pela GLC.
operand :: Int -> ParsedExpr -> Either ParseFailure ()
operand minimumBinding value
  | binding value >= minimumBinding = Right ()
  | otherwise = failure (tree value) "expr" "expected expression"

binary :: Int -> BinaryOp -> ParsedExpr -> LocatedToken -> ParsedExpr -> Either ParseFailure ParsedExpr
binary level op left token right = do
  operand level left
  operand level right
  pure (ParsedExpr (at (tree left) (EBinary (at token op) (tree left) (tree right))) level False)

unary :: Int -> UnaryOp -> LocatedToken -> ParsedExpr -> Either ParseFailure ParsedExpr
unary level op token value = do
  operand level value
  pure (ParsedExpr (at token (EUnary (at token op) (tree value))) level False)

comparison :: CompareOp -> ParsedExpr -> LocatedToken -> ParsedExpr -> Either ParseFailure ParsedExpr
comparison op left token right = do
  operand 6 left
  operand 7 right
  let part = at token (Comparison op (tree right))
      result = case locatedValue (tree left) of
        ECompare first parts | binding left == 6 -> ECompare first (parts <> (part :| []))
        _ -> ECompare (tree left) (part :| [])
  pure (ParsedExpr (at (tree left) result) 6 False)

conditional :: ParsedExpr -> ParsedExpr -> ParsedExpr -> Either ParseFailure ParsedExpr
conditional yes condition no = do
  operand 3 yes
  operand 3 condition
  pure (ParsedExpr (at (tree yes) (EConditional (tree yes) (tree condition) (tree no))) 2 False)

suffix :: ParsedExpr -> ExprNode -> Either ParseFailure ParsedExpr
suffix base node = do
  operand 11 base
  pure (primary (at (tree base) node))

asTarget :: ParsedExpr -> Either ParseFailure Target
asTarget value = case locatedValue (tree value) of
  EName name -> Right (at (tree value) (TargetName name))
  EIndex base index -> Right (at (tree value) (TargetIndex base index))
  EField base name -> Right (at (tree value) (TargetField base name))
  _ -> failure (tree value) "target" "invalid assignment target"

assignment :: ParsedExpr -> ParsedExpr -> Either ParseFailure Stmt
assignment left right = do
  target <- asTarget left
  pure (at target (SAssign target (tree right)))

augmented :: ParsedExpr -> Located AugOp -> ParsedExpr -> Either ParseFailure Stmt
augmented left op right = do
  target <- asTarget left
  pure (at target (SAugAssign target op (tree right)))

annotated :: ParsedExpr -> Type -> ParsedExpr -> Either ParseFailure Stmt
annotated left ty right = case locatedValue (tree left) of
  EName name | not (parenthesized left) -> Right (at name (SAnnAssign name ty (tree right)))
  _ -> failure (tree left) "annotated" "expected identifier"

requireClass :: Name -> Either ParseFailure Name
requireClass name = case locatedValue name of
  c : _ | c >= 'A' && c <= 'Z' -> Right name
  _ -> failure name "class_name" "expected class name"

namedType :: Name -> Either ParseFailure Type
namedType name = case locatedValue name of
  c : _ | c >= 'A' && c <= 'Z' -> Right (at name (TClass name))
  text@(c : _) | c >= 'a' && c <= 'z' && text /= "list"
                && all (\x -> x < 'A' || x > 'Z') text -> Right (at name (TVariable name))
  _ -> failure name "type" "expected type"

listType :: Name -> Type -> Either ParseFailure Type
listType name element
  | locatedValue name == "list" = Right (at name (TList element))
  | otherwise = failure name "type" "expected 'list'"

parseError :: ([LocatedToken], [String]) -> Either ParseFailure a
parseError (tokens, expected) =
  let actual = case tokens of { t : _ -> t; [] -> Located (SourcePos 1 1) TkEOF }
      description
        | "integer" `elem` expected = "expression"
        | locatedValue actual == TkComma && any (`elem` expected) ["']'", "')'"] = "expression"
        | locatedValue actual `elem` [TkElif, TkElse] = "expression"
        | "indent" `elem` expected = "INDENT (indented block)"
        | "':'" `elem` expected = "':'"
        | otherwise = case expected of { one : _ -> one; [] -> "expression" }
  in failure actual "lalr" ("expected " ++ description ++ ", got " ++ tokenName (locatedValue actual))

parseLALR :: FilePath -> String -> Either Diagnostic Program
parseLALR file source = lexSource file source >>= parseTokensLALR file (endPosition source)

parseTokensLALR :: FilePath -> SourcePos -> [LocatedToken] -> Either Diagnostic Program
parseTokensLALR file end tokens = do
  result <- case happyProgram [if locatedValue t == TkEOF then Located end TkEOF else t | t <- tokens] of
    Left (ParseFailure pos rule message) -> Left (Diagnostic file pos Syntactic (Just rule) message)
    Right value -> Right value
  checkParameterTokens file tokens
  validateContext file result
  pure result
}
