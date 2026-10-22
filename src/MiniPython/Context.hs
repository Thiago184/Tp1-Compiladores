-- | Restricoes de contexto exigidas no TP1; nao faz verificacao de tipos.
module MiniPython.Context (validateContext) where

import Control.Monad (unless)
import MiniPython.AST
import MiniPython.Diagnostic
import MiniPython.Source (Located (..))

data Context = Context { inFunction :: Bool, inLoop :: Bool, inMethod :: Bool }

validateContext :: FilePath -> Program -> Either Diagnostic ()
validateContext file (Located _ (Program items)) = mapM_ top items
  where
    initial = Context False False False
    invalid pos rule message = Left (Diagnostic file pos Contextual (Just rule)
      message)
    top (Located _ item) = case item of
      TopStatement value -> statement initial value
      TopClass definition -> classDefinition definition
    classDefinition (Located _ (Class _ _ (Located _ body))) = case body of
        ClassPass -> pure ()
        ClassFields _ methods -> mapM_ method methods
        ClassMethods methods -> mapM_ method methods
    method (Located _ (Method _ _ _ _ body)) = block (Context True False True) body
    block context (Located _ statements) = mapM_ (statement context) statements
    statement context (Located pos value) = case value of
      SAssign lhs rhs -> target context lhs >> expression context rhs
      SAnnAssign _ _ rhs -> expression context rhs
      SAugAssign lhs _ rhs -> target context lhs >> expression context rhs
      SExpr valueExpr -> expression context valueExpr
      SReturn result -> do
        unless (inFunction context) (invalid pos "simple" "'return' outside a function")
        mapM_ (expression context) result
      SBreak -> unless (inLoop context) (invalid pos "simple" "'break' outside a loop")
      SContinue -> unless (inLoop context) (invalid pos "simple" "'continue' outside a loop")
      SPass -> pure ()
      SIf branches alternative -> mapM_ (branch context) branches >> mapM_ (block context) alternative
      SWhile condition body -> expression context condition >> block context { inLoop = True } body
      SFor _ iterable body -> expression context iterable >> block context { inLoop = True } body
      -- Uma funcao nomeada nao captura self nem o contexto de lacos externos.
      SFunction (Located _ (Function _ _ _ body)) -> block (Context True False False) body
      SClass definition -> classDefinition definition
    branch context (Located _ (Branch condition body)) = expression context condition >> block context body
    target context (Located _ value) = case value of
      TargetName _ -> pure ()
      TargetIndex base index -> expression context base >> expression context index
      TargetField base _ -> expression context base
    expression context (Located pos value) = case value of
      ESelf -> unless (inMethod context) (invalid pos "atom" "'self' outside method")
      EList itemsExpr -> mapM_ (expression context) itemsExpr
      EUnary _ operand -> expression context operand
      EBinary _ left right -> expression context left >> expression context right
      ECompare first rest -> expression context first >> mapM_ (comparison context) rest
      ECall callee args -> expression context callee >> mapM_ (expression context) args
      EIndex base index -> expression context base >> expression context index
      EField base _ -> expression context base
      EConditional yes condition no -> mapM_ (expression context) [yes, condition, no]
      ELambda _ body -> expression context body
      _ -> pure ()
    comparison context (Located _ (Comparison _ value)) = expression context value
