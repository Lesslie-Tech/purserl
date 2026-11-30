-----------------------------------------------------------------------------
--
-- Module      : Language.PureScript.Ide.Matcher
-- Description : Matchers for psc-ide commands
-- Copyright   : Christoph Hegemann 2016
-- License     : MIT (http://opensource.org/licenses/MIT)
--
-- Maintainer  : Christoph Hegemann <christoph.hegemann1337@gmail.com>
-- Stability   : experimental
--
-- |
-- Matchers for psc-ide commands
-----------------------------------------------------------------------------

module Language.PureScript.Ide.Matcher
       ( Matcher
       , runMatcher
       -- for tests
       , flexMatcher
       ) where

import Protolude

import Control.Monad.Fail (fail)
import Language.PureScript.Json (FromJSON(..), withObject, (.:), (.:?))
import Data.ByteString qualified as BS
import Data.List (last, zip3)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Language.PureScript.Ide.Types (IdeDeclarationAnn, Match)
import Language.PureScript.Ide.Util (discardAnn, identifierFromIdeDeclaration, unwrapMatch)


type ScoredMatch a = (Match a, Double)

newtype Matcher a = Matcher (Endo [Match a]) deriving (Semigroup, Monoid)

instance FromJSON (Matcher IdeDeclarationAnn) where
  parseJSON = withObject "matcher" $ \o -> do
    (matcher :: Maybe Text) <- o .:? "matcher"
    case matcher of
      Just "flex" -> do
        params <- o .: "params"
        flexMatcher <$> params .: "search"
      Just "distance" -> do
        params <- o .: "params"
        distanceMatcher
          <$> params .: "search"
          <*> params .: "maximumDistance"
      Just s -> fail ("Unknown matcher: " <> show s)
      Nothing -> return mempty

-- | Matches any occurrence of the search string with intersections
--
-- The scoring measures how far the matches span the string where
-- closer is better.
-- Examples:
--   flMa matches flexMatcher. Score: 14.28
--   sons matches sortCompletions. Score: 6.25
flexMatcher :: Text -> Matcher IdeDeclarationAnn
flexMatcher p = mkMatcher (flexMatch p)

distanceMatcher :: Text -> Int -> Matcher IdeDeclarationAnn
distanceMatcher q maxDist = mkMatcher (distanceMatcher' q maxDist)

distanceMatcher' :: Text -> Int -> [Match IdeDeclarationAnn] -> [ScoredMatch IdeDeclarationAnn]
distanceMatcher' q maxDist = mapMaybe go
  where
    go m = let d = dist (T.unpack y)
               y = identifierFromIdeDeclaration (discardAnn (unwrapMatch m))
          in if d <= maxDist
             then Just (m, 1 / fromIntegral d)
             else Nothing
    dist = levenshtein (T.unpack q)

-- | The number of single-character insertions, deletions and substitutions that turn one string into the other.
levenshtein :: [Char] -> [Char] -> Int
levenshtein s t = last (foldl' step [0 .. length t] s)
  where
  step prev c = case prev of
    p : ps -> scanl (compute c) (p + 1) (zip3 t prev ps)
    [] -> []
  compute c left (tc, diag, up) = minimum [up + 1, left + 1, diag + fromEnum (tc /= c)]

mkMatcher :: ([Match a] -> [ScoredMatch a]) -> Matcher a
mkMatcher matcher = Matcher . Endo  $ fmap fst . sortCompletions . matcher

runMatcher :: Matcher a -> [Match a] -> [Match a]
runMatcher (Matcher m)= appEndo m

sortCompletions :: [ScoredMatch a] -> [ScoredMatch a]
sortCompletions = sortOn (Down . snd)

flexMatch :: Text -> [Match IdeDeclarationAnn] -> [ScoredMatch IdeDeclarationAnn]
flexMatch = mapMaybe . flexRate

flexRate :: Text -> Match IdeDeclarationAnn -> Maybe (ScoredMatch IdeDeclarationAnn)
flexRate p c = do
  score <- flexScore p (identifierFromIdeDeclaration (discardAnn (unwrapMatch c)))
  return (c, score)

-- FlexMatching ala Sublime.
-- Borrowed from: http://cdewaka.com/2013/06/fuzzy-pattern-matching-in-haskell/
--
-- The pattern abcd matches the first place where "ab" occurs, followed
-- somewhere later by c and then d. The match extends to the end of the string.
-- Positions are byte offsets in the UTF-8 encoding.
flexScore :: Text -> Text -> Maybe Double
flexScore pat str = case map (TE.encodeUtf8 . T.singleton) (T.unpack pat) of
  [] -> Nothing
  [c0] ->
    let (before, after) = BS.breakSubstring c0 hay
    in if BS.null after then Nothing else Just (calcScore (BS.length before) (BS.length before + BS.length c0))
  c0 : c1 : rest ->
    let
      lead = c0 <> c1
      go start
        | start + BS.length lead > BS.length hay = Nothing
        | lead `BS.isPrefixOf` BS.drop start hay && inOrder rest (BS.drop (start + BS.length lead) hay) = Just start
        | otherwise = go (start + 1)
    in (\start -> calcScore start (BS.length hay)) <$> go 0
  where
    hay = TE.encodeUtf8 str
    inOrder [] _ = True
    inOrder (t : ts) h =
      let after = snd (BS.breakSubstring t h)
      in not (BS.null after) && inOrder ts (BS.drop (BS.length t) after)
    calcScore :: Int -> Int -> Double
    calcScore start end =
      100.0 / fromIntegral ((1 + start) * (end - start + 1))
