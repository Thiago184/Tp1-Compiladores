module MiniPython.Diagnostic
  ( Phase (..), Diagnostic (..), renderDiagnostic, renderDiagnostics, reportDiagnostics ) where

import MiniPython.Source (SourcePos, renderPos)
import System.IO (hPutStr, stderr)

data Phase = Lexical | Syntactic | Contextual deriving (Eq, Show)

-- | A fase e a producao sao metadados; a mensagem e controlada pelo produtor
-- para permitir correspondencia exata com os arquivos .err oficiais.
-- A mensagem deve conter uma unica linha, sem quebra final. O parser registra
-- a producao e compoe o texto apropriado; nao ha sufixo automatico.
data Diagnostic = Diagnostic
  { diagnosticFile :: FilePath
  , diagnosticPos :: SourcePos
  , diagnosticPhase :: Phase
  , diagnosticProduction :: Maybe String
  , diagnosticMessage :: String
  } deriving (Eq, Show)

renderDiagnostic :: Diagnostic -> String
renderDiagnostic diagnostic =
  diagnosticFile diagnostic ++ ":" ++ renderPos (diagnosticPos diagnostic)
    ++ ": error: " ++ diagnosticMessage diagnostic

renderDiagnostics :: [Diagnostic] -> String
renderDiagnostics = unlines . map renderDiagnostic

reportDiagnostics :: [Diagnostic] -> IO ()
reportDiagnostics = hPutStr stderr . renderDiagnostics
