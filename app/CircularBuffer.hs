module CircularBuffer (CircularBuffer, push, newCB) where

import Control.Exception (assert)
import Data.Sequence (Seq (..), (|>))
import qualified Data.Sequence as Seqs

data CircularBuffer a = CircularBuffer
  { cap :: Int
  , inner :: Seq a
  }
  deriving (Show, Eq)

push :: a -> CircularBuffer a -> CircularBuffer a
push x (CircularBuffer c s) = CircularBuffer c s'
 where
  s' =
    if Seqs.length s < c
      then s |> x
      else case s of
        _last :<| rest -> rest |> x
        Empty -> assert (c <= 0) Empty -- if we are at capacity yet empty, then we must have a null buffer (no storage allowed)

newCB :: Int -> CircularBuffer a
newCB n = CircularBuffer n Empty

instance Foldable CircularBuffer where
  foldMap m (CircularBuffer _n s) = foldMap m s
