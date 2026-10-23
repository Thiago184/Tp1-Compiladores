{-# LANGUAGE GADTs #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | Diagnostico da MESMA expressao PEG gerada pelo quasi-quoter.
-- typed-peg 0.4 devolve apenas Fail. Esta passagem, usada so na falha,
-- conserva o maior offset visitado, inclusive em alternativas abandonadas.
-- A gramatica de tokens nao usa os operadores de layout de caracteres.
module MiniPython.PEGTrace (traceFailure) where

import qualified Data.Set as Set
import PEG.CharSet (memberCS)
import PEG.Grammar (Grammar (..))
import PEG.Key (Tabulate (ruleName))
import PEG.Syntax (PExp (..))

type Cursor = (Int, String)
type Failure = Maybe (Int, Set.Set String)
type Result = (Maybe Cursor, Failure)

merge :: Failure -> Failure -> Failure
merge Nothing b = b
merge a Nothing = a
merge a@(Just (i, xs)) b@(Just (j, ys))
  | i > j = a
  | j > i = b
  | otherwise = Just (i, Set.union xs ys)

traceFailure :: forall nt a. Grammar String nt a -> String -> (Int, [String])
traceFailure (Keyed rules start) input =
  case snd (walk "program" start (0, input)) of
    Nothing -> (0, ["program"])
    Just (offset, labels) -> (offset, Set.toList labels)
  where
    bad label (offset, _) = (Nothing, Just (offset, Set.singleton label))
    walk :: forall b. String -> PExp String nt b -> Cursor -> Result
    walk label expression cursor@(offset, rest) = case expression of
      Pure _ -> (Just cursor, Nothing)
      Term c -> match (== c)
      Sat chars -> match (`memberCS` chars)
      AnyChar -> match (const True)
      Str text -> literal text cursor
      Span chars -> chunk False chars
      Span1 chars -> chunk True chars
      NT key ->
        let name = ruleName key
            result = walk name (rules key) cursor
        in case result of
          (Nothing, Just (atOffset, _))
            | atOffset == offset && name `elem` ["atom", "typeExpr", "identifier"] -> bad name cursor
          _ -> result
      Seq first second -> case walk label first cursor of
        (Nothing, failure) -> (Nothing, failure)
        (Just next, earlier) -> let (result, later) = walk label second next
                               in (result, merge earlier later)
      Choice first second -> case walk label first cursor of
        (Nothing, earlier) -> let (result, later) = walk label second cursor
                             in (result, merge earlier later)
        result -> result
      Star body -> repeatBody body cursor Nothing
      Not body -> case fst (walk label body cursor) of
        Nothing -> (Just cursor, Nothing)
        Just _ -> bad label cursor
      Map _ body -> walk label body cursor
      Indent _ _ -> error "PEGTrace: layout must be represented by lexer tokens"
      Position _ _ -> error "PEGTrace: layout must be represented by lexer tokens"
      Align _ -> error "PEGTrace: layout must be represented by lexer tokens"
      where
        match predicate = case rest of
          c : cs | predicate c -> (Just (offset + 1, cs), Nothing)
          _ -> bad label cursor
        chunk required chars =
          let (prefix, suffix) = span (`memberCS` chars) rest
          in if required && null prefix then bad label cursor
             else (Just (offset + length prefix, suffix), Nothing)
        literal :: String -> Cursor -> Result
        literal [] next = (Just next, Nothing)
        literal (c : cs) next@(i, text) = case text of
          x : xs | c == x -> literal cs (i + 1, xs)
          _ -> bad label next
        repeatBody :: forall c. PExp String nt c -> Cursor -> Failure -> Result
        repeatBody body next previous = case walk label body next of
          (Nothing, failure) -> (Just next, merge previous failure)
          (Just after, failure)
            | fst after > fst next -> repeatBody body after (merge previous failure)
            | otherwise -> error "PEGTrace: nullable repetition"
traceFailure (Grammar _ _) _ = error "PEGTrace: expected pegGrammar declaration (Keyed)"
