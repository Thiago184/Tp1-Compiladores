module MiniPython.Source (SourcePos (..), Located (..), eofPos, renderPos) where

-- | Linha e coluna com base 1; 0:0 e reservado ao token EOF.
data SourcePos = SourcePos
  { sourceLine :: Int
  , sourceColumn :: Int
  } deriving (Eq, Ord, Show)

-- | Posicao do primeiro token de uma construcao.
data Located a = Located
  { location :: SourcePos
  , locatedValue :: a
  } deriving (Eq, Ord, Show)

eofPos :: SourcePos
eofPos = SourcePos 0 0

renderPos :: SourcePos -> String
renderPos (SourcePos line column) = show line ++ ":" ++ show column
