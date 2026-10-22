-- | Descendente recursivo sobre tokens, guiado por spec/grammar.bnf.
-- Os nomes das funcoes preservam os nao terminais (type usa type_).
module MiniPython.ParserRD (parseRD, parseTokensRD) where

import Control.Applicative ((<|>))
import Control.Monad (void)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Set as Set
import MiniPython.AST
import MiniPython.Context (validateContext)
import MiniPython.Diagnostic
import MiniPython.Lexer (lexSource)
import MiniPython.ParserSupport (endPosition, tokenName)
import MiniPython.Source (Located (..), SourcePos (..))
import MiniPython.Token
import Text.Megaparsec (Parsec, ParseError (..), ErrorFancy (..),
                        ParseErrorBundle (..), anySingle, customFailure, eof,
                        getInput, region, runParser, try)

data Failure = Failure SourcePos String String deriving (Eq, Ord, Show)
type Parser = Parsec Failure [LocatedToken]

parseRD :: FilePath -> String -> Either Diagnostic Program
parseRD file source = lexSource file source >>= parseTokensRD file (endPosition source)

-- A posicao real do fim e independente do EOF de apresentacao (0:0).
parseTokensRD :: FilePath -> SourcePos -> [LocatedToken] -> Either Diagnostic Program
parseTokensRD file end tokens = do
  tree <- case runParser program file positioned of
    Right value -> Right value
    Left bundle -> Left (diagnostic (NE.head (bundleErrors bundle)))
  validateContext file tree
  pure tree
  where
    positioned = map (\t -> if locatedValue t == TkEOF then Located end TkEOF else t) tokens
    diagnostic err = case err of
      FancyError _ errors -> case [f | ErrorCustom f <- Set.toList errors] of
        Failure pos rule message : _ -> Diagnostic file pos Syntactic (Just rule)
          message
        [] -> fallback
      _ -> fallback
    fallback = Diagnostic file end Syntactic (Just "program")
      "unexpected end of token stream"

production :: String -> Parser a -> Parser a
production name = region annotate
  where
    annotate (FancyError offset errors) = FancyError offset (Set.map tag errors)
    annotate other = other
    tag (ErrorCustom (Failure pos "" message)) = ErrorCustom (Failure pos name message)
    tag other = other

peek :: Parser Token
peek = maybe TkEOF locatedValue . first <$> getInput
  where first [] = Nothing
        first (x : _) = Just x

position :: Parser SourcePos
position = do
  input <- getInput
  pure $ case input of { x : _ -> location x; [] -> SourcePos 1 1 }

reject :: String -> Parser a
reject message = do
  pos <- position
  customFailure (Failure pos "" message)

expected :: String -> Parser a
expected description = do
  actual <- peek
  reject ("expected " ++ description ++ ", got " ++ tokenName actual)

takeToken :: Token -> Parser SourcePos
takeToken token = do
  actual <- peek
  if actual == token then location <$> anySingle else expected (if token == TkIndent then "INDENT (indented block)" else tokenName token)

accept :: Token -> Parser Bool
accept token = do
  actual <- peek
  if actual == token then takeToken token >> pure True else pure False

identifier :: Parser Name
identifier = do
  token <- peek
  case token of
    TkIdent name -> do pos <- position; void anySingle; pure (Located pos name)
    _ -> expected "identifier"

className :: Parser Name
className = do
  token <- peek
  case token of
    TkIdent (c : _) | c >= 'A' && c <= 'Z' -> identifier
    _ -> expected "class name beginning with an uppercase letter"

at :: Parser a -> Parser (Located a)
at parser = do pos <- position; Located pos <$> parser

program :: Parser Program
program = production "program" $ do
  start <- peek
  pos <- if start == TkEOF then pure (SourcePos 1 1) else position
  items <- top_items
  void (takeToken TkEOF)
  eof
  pure (Located pos (Program items))

top_items :: Parser [TopLevel]
top_items = production "top_items" $ do
  token <- peek
  if token == TkEOF then pure [] else (:) <$> top_item <*> top_items

top_item :: Parser TopLevel
top_item = production "top_item" $ at $ do
  value <- stmt
  pure $ case locatedValue value of
    SClass definition -> TopClass definition
    _ -> TopStatement value

stmts :: Parser (NonEmpty Stmt)
stmts = production "stmts" $ (:|) <$> stmt <*> stmts_tail

stmts_tail :: Parser [Stmt]
stmts_tail = production "stmts_tail" $ do
  token <- peek
  if token == TkDedent || token == TkEOF then pure [] else (:) <$> stmt <*> stmts_tail

stmt :: Parser Stmt
stmt = production "stmt" $ do
  token <- peek
  case token of
    TkIf -> if_stmt
    TkWhile -> while_stmt
    TkFor -> for_stmt
    TkDef -> at (SFunction <$> function_def)
    TkClass -> at (SClass <$> class_def)
    _ -> simple <* takeToken TkNewline

block :: Parser Block
block = production "block" $ do
  void (takeToken TkNewline)
  pos <- takeToken TkIndent
  body <- stmts
  void (takeToken TkDedent)
  pure (Located pos body)

simple :: Parser Stmt
simple = production "simple" $ do
  token <- peek
  case token of
    TkReturn -> at (takeToken TkReturn >> SReturn <$> return_value)
    TkBreak -> at (takeToken TkBreak >> pure SBreak)
    TkContinue -> at (takeToken TkContinue >> pure SContinue)
    TkPass -> at (takeToken TkPass >> pure SPass)
    TkElif -> expected "expression"
    TkElse -> expected "expression"
    _ -> annotated <|> assignment <|> augmented <|> at (SExpr <$> expr)

annotated :: Parser Stmt
annotated = production "annotated" $ do
  name <- try (identifier <* takeToken TkColon)
  annotationType <- type_
  void (takeToken TkAssign)
  value <- expr
  pure (Located (location name) (SAnnAssign name annotationType value))

assignment :: Parser Stmt
assignment = production "assignment" $ do
  lhs <- try (target <* takeToken TkAssign)
  rhs <- expr
  pure (Located (location lhs) (SAssign lhs rhs))

augmented :: Parser Stmt
augmented = production "augmented" $ do
  (lhs, op) <- try ((,) <$> target <*> aug_op)
  rhs <- expr
  pure (Located (location lhs) (SAugAssign lhs op rhs))

aug_op :: Parser (Located AugOp)
aug_op = production "aug_op" $ operator
  [(TkPlusEq, AugAdd), (TkMinusEq, AugSubtract), (TkStarEq, AugMultiply),
   (TkSlashEq, AugDivide), (TkDSlashEq, AugFloorDivide), (TkPercentEq, AugModulo)]

return_value :: Parser (Maybe Expr)
return_value = production "return_value" $ do
  token <- peek
  if token == TkNewline then pure Nothing else Just <$> expr

target :: Parser Target
target = production "target" $
  try (do base <- atom; finish <- target_suffixes; pure (finish base))
  <|> (do pos <- takeToken TkLParen; inner <- target; void (takeToken TkRParen)
          pure inner { location = pos })
  <|> (do name <- identifier; pure (Located (location name) (TargetName name)))

target_suffixes :: Parser (Expr -> Target)
target_suffixes = production "target_suffixes" $
  try (do next <- suffix; finish <- target_suffixes; pure (finish . next))
  <|> (do access <- member_or_index; pure (accessTarget access))

if_stmt :: Parser Stmt
if_stmt = production "if_stmt" $ at $ do
  pos <- takeToken TkIf
  cond <- expr
  void (takeToken TkColon)
  body <- block
  rest <- elif_parts
  alternative <- else_part
  pure (SIf (Located pos (Branch cond body) :| rest) alternative)

elif_parts :: Parser [Branch]
elif_parts = production "elif_parts" $ do
  pos <- position
  more <- accept TkElif
  if not more then pure [] else do
    cond <- expr
    void (takeToken TkColon)
    body <- block
    rest <- elif_parts
    pure (Located pos (Branch cond body) : rest)

else_part :: Parser (Maybe Block)
else_part = production "else_part" $ do
  present <- accept TkElse
  if present then takeToken TkColon >> Just <$> block else pure Nothing

while_stmt :: Parser Stmt
while_stmt = production "while_stmt" $ at $ do
  void (takeToken TkWhile)
  cond <- expr
  void (takeToken TkColon)
  SWhile cond <$> block

for_stmt :: Parser Stmt
for_stmt = production "for_stmt" $ at $ do
  void (takeToken TkFor)
  name <- identifier
  void (takeToken TkIn)
  iterable <- expr
  void (takeToken TkColon)
  SFor name iterable <$> block

function_def :: Parser FunctionDef
function_def = production "function_def" $ at $ do
  void (takeToken TkDef)
  name <- identifier
  void (takeToken TkLParen)
  params <- parameters
  uniqueNames [paramName | Located _ (Parameter paramName _) <- params]
  void (takeToken TkRParen)
  result <- return_type
  void (takeToken TkColon)
  Function name params result <$> block

parameters :: Parser [Parameter]
parameters = production "parameters" $ do
  token <- peek
  if token == TkRParen then pure [] else (:) <$> parameter <*> parameters_tail

parameters_tail :: Parser [Parameter]
parameters_tail = production "parameters_tail" $ do
  more <- accept TkComma
  if more then parameters_after_comma else pure []

parameters_after_comma :: Parser [Parameter]
parameters_after_comma = production "parameters_after_comma" parameters

parameter :: Parser Parameter
parameter = production "parameter" $ at (Parameter <$> identifier <*> annotation)

annotation :: Parser (Maybe Type)
annotation = production "annotation" $ do
  present <- accept TkColon
  if present then Just <$> type_ else pure Nothing

return_type :: Parser (Maybe Type)
return_type = production "return_type" $ do
  present <- accept TkArrow
  if present then Just <$> type_ else pure Nothing

class_def :: Parser ClassDef
class_def = production "class_def" $ at $ do
  void (takeToken TkClass)
  name <- className
  parent <- superclass
  void (takeToken TkColon)
  void (takeToken TkNewline)
  void (takeToken TkIndent)
  body <- class_body
  void (takeToken TkDedent)
  pure (Class name parent body)

superclass :: Parser (Maybe Name)
superclass = production "superclass" $ do
  present <- accept TkLParen
  if not present then pure Nothing else do
    empty <- accept TkRParen
    if empty then pure Nothing else Just <$> className <* takeToken TkRParen

class_body :: Parser ClassBody
class_body = production "class_body" $ at $ do
  token <- peek
  case token of
    TkPass -> takeToken TkPass >> takeToken TkNewline >> pure ClassPass
    TkDef -> ClassMethods <$> ((:|) <$> method <*> methods)
    _ -> ClassFields <$> ((:|) <$> field <*> fields) <*> methods

field :: Parser FieldDef
field = production "field" $ at $ do
  name <- identifier
  void (takeToken TkColon)
  typ <- type_
  void (takeToken TkNewline)
  pure (Field name typ)

fields :: Parser [FieldDef]
fields = production "fields" $ do
  token <- peek
  case token of
    TkIdent _ -> (:) <$> field <*> fields
    _ -> pure []

methods :: Parser [MethodDef]
methods = production "methods" $ do
  token <- peek
  if token == TkDef then (:) <$> method <*> methods else pure []

method :: Parser MethodDef
method = production "method" $ at $ do
  void (takeToken TkDef)
  name <- identifier
  void (takeToken TkLParen)
  receiver <- (`Located` "self") <$> takeToken TkSelf
  params <- method_parameters
  uniqueNames (receiver : [paramName | Located _ (Parameter paramName _) <- params])
  void (takeToken TkRParen)
  result <- return_type
  void (takeToken TkColon)
  Method name receiver params result <$> block

method_parameters :: Parser [Parameter]
method_parameters = production "method_parameters" $ do
  more <- accept TkComma
  if more then parameters else pure []

type_ :: Parser Type
type_ = production "type" $ at $ do
  token <- peek
  case token of
    TkIntKw -> takeToken TkIntKw >> pure TInt
    TkFloatKw -> takeToken TkFloatKw >> pure TFloat
    TkBoolKw -> takeToken TkBoolKw >> pure TBool
    TkStrKw -> takeToken TkStrKw >> pure TStr
    TkNoneKw -> takeToken TkNoneKw >> pure TNone
    TkIdent "list" -> do
      void identifier
      void (takeToken TkLBracket)
      inner <- type_
      void (takeToken TkRBracket)
      pure (TList inner)
    TkIdent (c : _) | c >= 'A' && c <= 'Z' -> TClass <$> className
    TkIdent name@(c : _) | c >= 'a' && c <= 'z'
                         && all (\x -> x < 'A' || x > 'Z') name -> TVariable <$> identifier
    TkLParen -> do
      void (takeToken TkLParen)
      args <- types
      void (takeToken TkRParen)
      void (takeToken TkArrow)
      TFunction args <$> type_
    _ -> expected "type"

types :: Parser [Type]
types = production "types" $ do
  token <- peek
  if token == TkRParen then pure [] else (:) <$> type_ <*> types_tail

types_tail :: Parser [Type]
types_tail = production "types_tail" $ do
  more <- accept TkComma
  if more then types_after_comma else pure []

types_after_comma :: Parser [Type]
types_after_comma = production "types_after_comma" types

-- As alternativas fechadas/abertas seguem a GLC, inclusive o alcance de lambda.
expr :: Parser Expr
expr = production "expr" (try c_cond <|> o_cond)

c_cond :: Parser Expr
c_cond = production "c_cond" $ do base <- c_or; c_cond_tail base

c_cond_tail :: Expr -> Parser Expr
c_cond_tail base = production "c_cond_tail" $ do
  present <- accept TkIf
  if not present then pure base else do
    cond <- condition
    void (takeToken TkElse)
    other <- c_cond
    pure (Located (location base) (EConditional base cond other))

o_cond :: Parser Expr
o_cond = production "o_cond" $ try o_or <|> do
  base <- c_or
  void (takeToken TkIf)
  cond <- condition
  void (takeToken TkElse)
  other <- o_cond
  pure (Located (location base) (EConditional base cond other))

condition :: Parser Expr
condition = production "condition" (try c_or <|> o_or)

c_or :: Parser Expr
c_or = production "c_or" $ do first <- c_and; foldBinary first <$> c_or_tail

c_or_tail :: Parser [(Located BinaryOp, Expr)]
c_or_tail = production "c_or_tail" (closedTail [(TkOr, Or)] c_and c_or_tail)

o_or :: Parser Expr
o_or = production "o_or" $ openBinary c_and o_and (operator [(TkOr, Or)])

c_and :: Parser Expr
c_and = production "c_and" $ do first <- c_not; foldBinary first <$> c_and_tail

c_and_tail :: Parser [(Located BinaryOp, Expr)]
c_and_tail = production "c_and_tail" (closedTail [(TkAnd, And)] c_not c_and_tail)

o_and :: Parser Expr
o_and = production "o_and" $ openBinary c_not o_not (operator [(TkAnd, And)])

c_not :: Parser Expr
c_not = production "c_not" $ unaryNot c_not c_compare

o_not :: Parser Expr
o_not = production "o_not" $ unaryNot o_not o_compare

c_compare :: Parser Expr
c_compare = production "c_compare" $ do first <- c_sum; comparison first <$> c_compare_tail

c_compare_tail :: Parser [(Located CompareOp, Expr)]
c_compare_tail = production "c_compare_tail" $ do
  token <- peek
  if token `elem` map fst comparisons
    then (:) <$> ((,) <$> compare_op <*> c_sum) <*> c_compare_tail
    else pure []

o_compare :: Parser Expr
o_compare = production "o_compare" $ do
  (first, rest) <- openChain c_sum o_sum compare_op
  pure (comparison first rest)

compare_op :: Parser (Located CompareOp)
compare_op = production "compare_op" (operator comparisons)

comparisons :: [(Token, CompareOp)]
comparisons = [(TkEqEq, Equal), (TkNeq, NotEqual), (TkLt, Less),
               (TkLe, LessEqual), (TkGt, Greater), (TkGe, GreaterEqual)]

c_sum :: Parser Expr
c_sum = production "c_sum" $ do first <- c_product; foldBinary first <$> c_sum_tail

c_sum_tail :: Parser [(Located BinaryOp, Expr)]
c_sum_tail = production "c_sum_tail" $ do
  token <- peek
  if token `elem` [TkPlus, TkMinus]
    then (:) <$> ((,) <$> add_op <*> c_product) <*> c_sum_tail else pure []

o_sum :: Parser Expr
o_sum = production "o_sum" (openBinary c_product o_product add_op)

add_op :: Parser (Located BinaryOp)
add_op = production "add_op" (operator [(TkPlus, Add), (TkMinus, Subtract)])

c_product :: Parser Expr
c_product = production "c_product" $ do first <- c_power; foldBinary first <$> c_product_tail

c_product_tail :: Parser [(Located BinaryOp, Expr)]
c_product_tail = production "c_product_tail" $ do
  token <- peek
  if token `elem` [TkStar, TkSlash, TkDSlash, TkPercent]
    then (:) <$> ((,) <$> mul_op <*> c_power) <*> c_product_tail else pure []

o_product :: Parser Expr
o_product = production "o_product" (openBinary c_power o_power mul_op)

mul_op :: Parser (Located BinaryOp)
mul_op = production "mul_op" $ operator
  [(TkStar, Multiply), (TkSlash, Divide), (TkDSlash, FloorDivide), (TkPercent, Modulo)]

c_power :: Parser Expr
c_power = production "c_power" $ do first <- c_unary; c_power_tail first

c_power_tail :: Expr -> Parser Expr
c_power_tail first = production "c_power_tail" $ do
  token <- peek
  if token /= TkDStar then pure first else do
    op <- operator [(TkDStar, Power)]
    binary first op <$> c_power

o_power :: Parser Expr
o_power = production "o_power" $ try o_unary <|> do
  first <- c_unary
  op <- operator [(TkDStar, Power)]
  binary first op <$> o_power

c_unary :: Parser Expr
c_unary = production "c_unary" (unarySign c_unary primary_closed)

o_unary :: Parser Expr
o_unary = production "o_unary" (unarySign o_unary primary_open)

primary_closed :: Parser Expr
primary_closed = production "primary_closed" $ do base <- atom; suffixes base

primary_open :: Parser Expr
primary_open = production "primary_open" lambda_expr

atom :: Parser Expr
atom = production "atom" $ at $ do
  token <- peek
  case token of
    TkIntLit value -> anySingle >> pure (EInt value)
    TkFloatLit value -> anySingle >> pure (EFloat value)
    TkStrLit value -> anySingle >> pure (EString value)
    TkBoolLit value -> anySingle >> pure (EBool value)
    TkNoneKw -> anySingle >> pure ENone
    TkIdent _ -> EName <$> identifier
    TkSelf -> anySingle >> pure ESelf
    TkIntKw -> EConversion <$> conversion
    TkFloatKw -> EConversion <$> conversion
    TkStrKw -> EConversion <$> conversion
    TkBoolKw -> EConversion <$> conversion
    TkLParen -> do
      void (takeToken TkLParen)
      inner <- expr
      void (takeToken TkRParen)
      pure (locatedValue inner)
    TkLBracket -> do
      void (takeToken TkLBracket)
      items <- arguments TkRBracket
      void (takeToken TkRBracket)
      pure (EList items)
    _ -> expected "expression"

conversion :: Parser Conversion
conversion = production "conversion" $ locatedValue <$> operator
  [(TkIntKw, ToInt), (TkFloatKw, ToFloat), (TkStrKw, ToStr), (TkBoolKw, ToBool)]

suffixes :: Expr -> Parser Expr
suffixes base = production "suffixes" $ do
  token <- peek
  if token `elem` [TkLParen, TkLBracket, TkDot]
    then do next <- suffix; suffixes (next base) else pure base

suffix :: Parser (Expr -> Expr)
suffix = production "suffix" $ do
  token <- peek
  if token == TkLParen then do
    void (takeToken TkLParen)
    args <- arguments TkRParen
    void (takeToken TkRParen)
    pure (\base -> Located (location base) (ECall base args))
  else applyAccess <$> member_or_index

data Access = FieldAccess Name | IndexAccess Expr

applyAccess :: Access -> Expr -> Expr
applyAccess access base = Located (location base) $ case access of
  FieldAccess name -> EField base name
  IndexAccess index -> EIndex base index

accessTarget :: Access -> Expr -> Target
accessTarget access base = Located (location base) $ case access of
  FieldAccess name -> TargetField base name
  IndexAccess index -> TargetIndex base index

member_or_index :: Parser Access
member_or_index = production "member_or_index" $ do
  token <- peek
  case token of
    TkDot -> do
      void (takeToken TkDot)
      name <- identifier
      pure (FieldAccess name)
    TkLBracket -> do
      void (takeToken TkLBracket)
      index <- expr
      void (takeToken TkRBracket)
      pure (IndexAccess index)
    _ -> expected "'.' or '['"

arguments :: Token -> Parser [Expr]
arguments closing = production "arguments" $ do
  token <- peek
  if token == closing then pure [] else (:) <$> expr <*> arguments_tail closing

arguments_tail :: Token -> Parser [Expr]
arguments_tail closing = production "arguments_tail" $ do
  more <- accept TkComma
  if more then arguments_after_comma closing else pure []

arguments_after_comma :: Token -> Parser [Expr]
arguments_after_comma closing = production "arguments_after_comma" (arguments closing)

lambda_expr :: Parser Expr
lambda_expr = production "lambda_expr" $ at $ do
  void (takeToken TkLambda)
  names <- lambda_parameters
  uniqueNames names
  void (takeToken TkColon)
  ELambda names <$> expr

lambda_parameters :: Parser [Name]
lambda_parameters = production "lambda_parameters" $ do
  token <- peek
  if token == TkColon then pure [] else (:) <$> identifier <*> lambda_parameters_tail

lambda_parameters_tail :: Parser [Name]
lambda_parameters_tail = production "lambda_parameters_tail" $ do
  more <- accept TkComma
  if more then lambda_parameters_after_comma else pure []

lambda_parameters_after_comma :: Parser [Name]
lambda_parameters_after_comma = production "lambda_parameters_after_comma" lambda_parameters

operator :: [(Token, a)] -> Parser (Located a)
operator table = do
  token <- peek
  case lookup token table of
    Just value -> at (anySingle >> pure value)
    Nothing -> expected (unwords (map (tokenName . fst) table))

binary :: Expr -> Located BinaryOp -> Expr -> Expr
binary left op right = Located (location left) (EBinary op left right)

foldBinary :: Expr -> [(Located BinaryOp, Expr)] -> Expr
foldBinary = foldl (\left (op, right) -> binary left op right)

closedTail :: [(Token, BinaryOp)] -> Parser Expr
           -> Parser [(Located BinaryOp, Expr)] -> Parser [(Located BinaryOp, Expr)]
closedTail table operand rest = do
  token <- peek
  if token `elem` map fst table
    then (:) <$> ((,) <$> operator table <*> operand) <*> rest else pure []

-- Coleta a cauda de o_* e dobra a esquerda, apesar da recursao a direita na BNF.
openChain :: Parser Expr -> Parser Expr -> Parser (Located op)
          -> Parser (Expr, [(Located op, Expr)])
openChain closed opened op = try ((\x -> (x, [])) <$> opened) <|> do
  first <- closed
  operation <- op
  (next, rest) <- openChain closed opened op
  pure (first, (operation, next) : rest)

openBinary :: Parser Expr -> Parser Expr -> Parser (Located BinaryOp) -> Parser Expr
openBinary closed opened op = uncurry foldBinary <$> openChain closed opened op

comparison :: Expr -> [(Located CompareOp, Expr)] -> Expr
comparison first [] = first
comparison first (item : rest) = Located (location first)
  (ECompare first (make item :| map make rest))
  where make (Located pos op, value) = Located pos (Comparison op value)

unaryNot :: Parser Expr -> Parser Expr -> Parser Expr
unaryNot recursive next = do
  token <- peek
  if token == TkNot then do
    pos <- takeToken TkNot
    value <- recursive
    pure (Located pos (EUnary (Located pos Not) value))
  else next

unarySign :: Parser Expr -> Parser Expr -> Parser Expr
unarySign recursive next = do
  token <- peek
  if token `elem` [TkPlus, TkMinus] then do
    op <- add_op
    value <- recursive
    let sign = case locatedValue op of { Add -> Positive; _ -> Negative }
    pure (Located (location op) (EUnary (Located (location op) sign) value))
  else next

-- Confere a lista completa no delimitador, como nos diagnosticos oficiais.
uniqueNames :: [Name] -> Parser ()
uniqueNames = go Set.empty
  where
    go _ [] = pure ()
    go seen (Located _ name : rest)
      | Set.member name seen = reject ("duplicate parameter: '" ++ name ++ "'")
      | otherwise = go (Set.insert name seen) rest
