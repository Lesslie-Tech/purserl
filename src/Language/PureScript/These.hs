-- | A value of one type, another, or both.
module Language.PureScript.These
  ( These(..)
  , these
  , mergeTheseWith
  ) where

import Prelude

data These a b = This a | That b | These a b
  deriving (Show, Eq)

these :: (a -> c) -> (b -> c) -> (a -> b -> c) -> These a b -> c
these f _ _ (This a) = f a
these _ g _ (That b) = g b
these _ _ h (These a b) = h a b

-- | Combines the sides with an operation when both are there.
mergeTheseWith :: (a -> c) -> (b -> c) -> (c -> c -> c) -> These a b -> c
mergeTheseWith f g op = these f g (\a b -> f a `op` g b)
