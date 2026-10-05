-- | AST compartilhada pelos tres parsers. Nao deriva Show: a impressao
-- publica sera feita por Data.Tree.drawTree na etapa de apresentacao.
module MiniPython.AST where

import Data.List.NonEmpty (NonEmpty)
import MiniPython.Source (Located)

type Name = Located String
type Program = Located ProgramNode
data ProgramNode = Program [TopLevel] deriving (Eq)

type TopLevel = Located TopLevelNode
data TopLevelNode = TopStatement Stmt | TopClass ClassDef deriving (Eq)

-- | Um bloco sintatico contem pelo menos uma instrucao.
type Block = Located (NonEmpty Stmt)

-- | Tipos escritos no fonte, nao resultados de inferencia.
type Type = Located TypeNode
data TypeNode
  = TInt | TFloat | TBool | TStr | TNone
  | TList Type | TFunction [Type] Type | TClass Name | TVariable Name
  deriving (Eq)

type Parameter = Located ParameterNode
data ParameterNode = Parameter Name (Maybe Type) deriving (Eq)

type FunctionDef = Located FunctionNode
data FunctionNode = Function Name [Parameter] (Maybe Type) Block deriving (Eq)

-- | Campos: nome, self, parametros comuns, retorno opcional, corpo.
type MethodDef = Located MethodNode
data MethodNode = Method Name Name [Parameter] (Maybe Type) Block deriving (Eq)

type FieldDef = Located FieldNode
data FieldNode = Field Name Type deriving (Eq)

type ClassDef = Located ClassNode
data ClassNode = Class Name (Maybe Name) ClassBody deriving (Eq)

type ClassBody = Located ClassBodyNode
data ClassBodyNode
  = ClassPass
  | ClassFields (NonEmpty FieldDef) [MethodDef]
  | ClassMethods (NonEmpty MethodDef)
  deriving (Eq)

type Target = Located TargetNode
data TargetNode
  = TargetName Name | TargetIndex Expr Expr | TargetField Expr Name
  deriving (Eq)

type Stmt = Located StmtNode
data StmtNode
  = SAssign Target Expr
  | SAnnAssign Name Type Expr
  | SAugAssign Target (Located AugOp) Expr
  | SExpr Expr | SReturn (Maybe Expr) | SBreak | SContinue | SPass
  | SIf (NonEmpty Branch) (Maybe Block)
  | SWhile Expr Block | SFor Name Expr Block | SFunction FunctionDef | SClass ClassDef
  deriving (Eq)

type Branch = Located BranchNode
data BranchNode = Branch Expr Block deriving (Eq)

type Expr = Located ExprNode
data ExprNode
  = EInt Integer | EFloat Double | EString String | EBool Bool | ENone
  | EName Name | ESelf | EConversion Conversion | EList [Expr]
  | EUnary (Located UnaryOp) Expr
  | EBinary (Located BinaryOp) Expr Expr
  -- Preserva a cadeia a < b < c, sem gerar (a < b) < c.
  | ECompare Expr (NonEmpty Comparison)
  | ECall Expr [Expr] | EIndex Expr Expr | EField Expr Name
  -- Valor se verdadeiro, condicao, valor se falso.
  | EConditional Expr Expr Expr
  | ELambda [Name] Expr
  deriving (Eq)

type Comparison = Located ComparisonNode
data ComparisonNode = Comparison CompareOp Expr deriving (Eq)

data Conversion = ToInt | ToFloat | ToStr | ToBool deriving (Eq)
data UnaryOp = Positive | Negative | Not deriving (Eq)
data BinaryOp = Add | Subtract | Multiply | Divide | FloorDivide | Modulo | Power | And | Or
  deriving (Eq)
data CompareOp = Equal | NotEqual | Less | LessEqual | Greater | GreaterEqual deriving (Eq)
-- **= nao pertence ao MiniPython.
data AugOp = AugAdd | AugSubtract | AugMultiply | AugDivide | AugFloorDivide | AugModulo
  deriving (Eq)
