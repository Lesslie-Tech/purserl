-- | Evaluation on other cores, using the sparks of GHC.
module Language.PureScript.Parallel (sparkEach) where

import Prelude

import GHC.Conc (par, pseq)

-- | Starts evaluating @f x@ to weak head normal form on another core for every element @x@, and returns the list.
sparkEach :: (a -> b) -> [a] -> [a]
sparkEach f xs = foldr (\x rest -> f x `par` rest) () xs `pseq` xs
