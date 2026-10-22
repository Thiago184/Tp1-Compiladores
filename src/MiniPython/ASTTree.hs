-- | Rotulos explicitos: a AST nao depende de instancias Show derivadas.
module MiniPython.ASTTree (toTree, stmtTree, exprTree) where

import Data.Foldable (toList)
import Data.Tree (Tree (..))
import MiniPython.AST
import MiniPython.Source (Located (..))

toTree :: Program -> Tree String
toTree (Located _ (Program items)) = Node "Program" (map top items)
  where
    top (Located _ (TopStatement statement)) = stmtTree statement
    top (Located _ (TopClass definition)) = classTree definition

stmtTree :: Stmt -> Tree String
stmtTree (Located _ statement) = case statement of
  SAssign (Located _ (TargetName name)) value -> Node ("SAssign " ++ named name) [exprTree value]
  SAssign target value -> Node "SAssign" [targetTree target, exprTree value]
  -- O exemplo do enunciado imprime x: int = ... como SAssign x.
  -- A anotacao continua preservada na AST em memoria.
  SAnnAssign name _ value -> Node ("SAssign " ++ named name) [exprTree value]
  SAugAssign target op value -> Node ("SAugAssign " ++ augName (locatedValue op))
    [targetTree target, exprTree value]
  SExpr value -> Node "SExpr" [exprTree value]
  SReturn value -> Node "SReturn" (map exprTree (toList value))
  SBreak -> leaf "SBreak"
  SContinue -> leaf "SContinue"
  SPass -> leaf "SPass"
  SIf branches alternative -> Node "SIf"
    (map branch (toList branches) ++ map (Node "Else" . blockTrees) (toList alternative))
  SWhile condition body -> Node "SWhile" (exprTree condition : blockTrees body)
  SFor name iterable body -> Node ("SFor " ++ named name) (exprTree iterable : blockTrees body)
  SFunction definition -> functionTree definition
  SClass definition -> classTree definition
  where
    branch (Located _ (Branch condition body)) = Node "Branch" (exprTree condition : blockTrees body)

exprTree :: Expr -> Tree String
exprTree (Located _ expression) = case expression of
  EInt value -> leaf ("EInt " ++ show value)
  EFloat value -> leaf ("EFloat " ++ show value)
  EString value -> leaf ("EString " ++ show value)
  EBool value -> leaf ("EBool " ++ if value then "True" else "False")
  ENone -> leaf "ENone"
  EName name -> leaf ("EName " ++ named name)
  ESelf -> leaf "ESelf"
  EConversion value -> leaf ("EConversion " ++ conversionName value)
  EList values -> Node "EList" (map exprTree values)
  EUnary op value -> Node ("EUnary " ++ unaryName (locatedValue op)) [exprTree value]
  EBinary op left right -> Node ("EBinOp " ++ binaryName (locatedValue op)) (map exprTree [left, right])
  ECompare first rest -> Node "ECompare" (exprTree first : map comparison (toList rest))
  ECall callee args -> Node "ECall" (exprTree callee : map exprTree args)
  EIndex base index -> Node "EIndex" (map exprTree [base, index])
  EField base name -> Node ("EField " ++ named name) [exprTree base]
  EConditional yes condition no -> Node "EConditional" (map exprTree [yes, condition, no])
  ELambda names body -> Node ("ELambda" ++ concatMap ((" " ++) . named) names) [exprTree body]
  where
    comparison (Located _ (Comparison op value)) = Node ("Comparison " ++ compareName op) [exprTree value]

targetTree :: Target -> Tree String
targetTree (Located _ target) = case target of
  TargetName name -> leaf ("TargetName " ++ named name)
  TargetIndex base index -> Node "TargetIndex" (map exprTree [base, index])
  TargetField base name -> Node ("TargetField " ++ named name) [exprTree base]

functionTree :: FunctionDef -> Tree String
functionTree (Located _ (Function name params result body)) = Node ("Function " ++ named name)
  (signature params result ++ blockTrees body)

classTree :: ClassDef -> Tree String
classTree (Located _ (Class name parent (Located _ body))) = Node ("Class " ++ named name)
  (map (leaf . ("Superclass " ++) . named) (toList parent) ++ members body)
  where
    members ClassPass = [leaf "Pass"]
    members (ClassFields fields methods) = map field (toList fields) ++ map method methods
    members (ClassMethods methods) = map method (toList methods)
    field (Located _ (Field fieldName typ)) = Node ("Field " ++ named fieldName) [typeTree typ]
    method (Located _ (Method methodName receiver params result block)) = Node ("Method " ++ named methodName)
      (leaf ("Self " ++ named receiver) : signature params result ++ blockTrees block)

signature :: [Parameter] -> Maybe Type -> [Tree String]
signature params result = [Node "Parameters" (map parameter params)]
  ++ map (\typ -> Node "ReturnType" [typeTree typ]) (toList result)
  where
    parameter (Located _ (Parameter name annotation)) = Node ("Parameter " ++ named name)
      (map typeTree (toList annotation))

typeTree :: Type -> Tree String
typeTree (Located _ typ) = case typ of
  TInt -> leaf "TInt"
  TFloat -> leaf "TFloat"
  TBool -> leaf "TBool"
  TStr -> leaf "TStr"
  TNone -> leaf "TNone"
  TList inner -> Node "TList" [typeTree inner]
  TFunction args result -> Node "TFunction" [Node "Arguments" (map typeTree args), Node "Result" [typeTree result]]
  TClass name -> leaf ("TClass " ++ named name)
  TVariable name -> leaf ("TVariable " ++ named name)

blockTrees :: Block -> [Tree String]
blockTrees = map stmtTree . toList . locatedValue

named :: Name -> String
named = locatedValue

leaf :: String -> Tree String
leaf text = Node text []

binaryName :: BinaryOp -> String
binaryName op = case op of
  Add -> "Add"; Subtract -> "Subtract"; Multiply -> "Multiply"; Divide -> "Divide"
  FloorDivide -> "FloorDivide"; Modulo -> "Modulo"; Power -> "Power"; And -> "And"; Or -> "Or"

unaryName :: UnaryOp -> String
unaryName op = case op of { Positive -> "Positive"; Negative -> "Negative"; Not -> "Not" }

compareName :: CompareOp -> String
compareName op = case op of
  Equal -> "Equal"; NotEqual -> "NotEqual"; Less -> "Less"; LessEqual -> "LessEqual"
  Greater -> "Greater"; GreaterEqual -> "GreaterEqual"

augName :: AugOp -> String
augName op = case op of
  AugAdd -> "Add"; AugSubtract -> "Subtract"; AugMultiply -> "Multiply"
  AugDivide -> "Divide"; AugFloorDivide -> "FloorDivide"; AugModulo -> "Modulo"

conversionName :: Conversion -> String
conversionName value = case value of { ToInt -> "int"; ToFloat -> "float"; ToStr -> "str"; ToBool -> "bool" }
