module Language.PureScript.Make.Cache
  ( ContentHash
  , hash
  , CacheDb
  , CacheInfo(..)
  , checkChanged
  , removeModules
  , markNeedsRecheck
  , needsRecheck
  , normaliseForCache
  ) where

import Prelude

import Data.Binary (Binary(..))
import Data.ByteString qualified as BS
import Data.Hashable (hashWithSalt)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Map.Merge.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Monoid (All(..))
import Data.Set (Set)
import Language.PureScript.These (These(..))
import Data.Time.Calendar (Day(..))
import Data.Time.Clock (UTCTime(..), diffTimeToPicoseconds, picosecondsToDiffTime)
import Data.Traversable (for)
import System.FilePath qualified as FilePath
import Control.DeepSeq (NFData)

import Language.PureScript.Names (ModuleName)

-- purserl
import System.IO.Unsafe (unsafePerformIO)
import Control.Monad (when)
--

-- | Defines the hash algorithm we use for cache invalidation of input files.
-- This is a fast, non-cryptographic hash. It's used purely to detect content
-- changes (there's no adversarial threat model here), so a cryptographic
-- hash like the SHA512 this used to be would just spend CPU for no benefit.
newtype ContentHash = ContentHash
  { unContentHash :: (Int, Int) }
  deriving (Show, Eq, Ord, NFData)
  deriving newtype (Binary)

-- No Binary instance for UTCTime in the boot 'binary' package (it doesn't
-- depend on 'time'), so this is hand-written to let 'CacheInfo' derive
-- Binary via its underlying Map.
instance Binary UTCTime where
  put t = put (toModifiedJulianDay (utctDay t)) >> put (diffTimeToPicoseconds (utctDayTime t))
  get = UTCTime . ModifiedJulianDay <$> get <*> (picosecondsToDiffTime <$> get)

hash :: BS.ByteString -> ContentHash
hash bs = ContentHash (hashWithSalt 0 bs, hashWithSalt 1 bs)

type CacheDb = Map ModuleName CacheInfo

-- | A CacheInfo contains all of the information we need to store about a
-- particular module in the cache database.
newtype CacheInfo = CacheInfo
  { unCacheInfo :: Map FilePath (UTCTime, ContentHash) }
  deriving stock (Show)
  deriving newtype (Eq, Ord, Semigroup, Monoid, Binary)

-- | Given a module name, and a map containing the associated input files
-- together with current metadata i.e. timestamps and hashes, check whether the
-- input files have changed, based on comparing with the database stored in the
-- monadic state.
--
-- The CacheInfo in the return value should be stored in the cache for future
-- builds.
--
-- The Bool in the return value indicates whether it is safe to use existing
-- build artifacts for this module, at least based on the timestamps and hashes
-- of the module's input files.
--
-- If the timestamps are the same as those in the database, assume the file is
-- unchanged, and return True without checking hashes.
--
-- If any of the timestamps differ from what is in the database, check the
-- hashes of those files. In this case, update the database with any changed
-- timestamps and hashes, and return True if and only if all of the hashes are
-- unchanged.
checkChanged
  :: Monad m
  => CacheDb
  -> ModuleName
  -> FilePath
  -> Map FilePath (UTCTime, m ContentHash)
  -> m (CacheInfo, Bool)
checkChanged cacheDb mn basePath currentInfo = do

  let dbInfo = Map.delete recheckKey $ unCacheInfo $ fromMaybe mempty (Map.lookup mn cacheDb)
  (newInfo, isUpToDate) <-
    fmap mconcat $
      for (Map.toList (alignMaps dbInfo currentInfo)) $ \(normaliseForCache basePath -> fp, aligned) -> do
        case aligned of
          This _ -> do
            -- One of the input files listed in the cache no longer exists;
            -- remove that file from the cache and note that the module needs
            -- rebuilding
            -- caching let !_ = unsafePerformIO $ putStrLn (show ("checkChanged.This: removed a file", fp))
            pure (Map.empty, All False)
          That (timestamp, getHash) -> do
            -- The module has a new input file; add it to the cache and
            -- note that the module needs rebuilding.
            newHash <- getHash
            -- caching let !_ = unsafePerformIO $ putStrLn (show ("checkChanged.That: new file", fp, show (fmap (fmap ((const ()))) currentInfo), (Map.lookup mn cacheDb)))
            pure (Map.singleton fp (timestamp, newHash), All False)
          These db@(dbTimestamp, _) (newTimestamp, _) | dbTimestamp == newTimestamp -> do
            -- This file exists both currently and in the cache database,
            -- and the timestamp is unchanged, so we skip checking the
            -- hash.
            -- caching let !_ = unsafePerformIO $ putStrLn (show ("checkChanged.These: hit mtime", fp))
            pure (Map.singleton fp db, mempty)
          These (_, dbHash) (newTimestamp, getHash) -> do
            -- This file exists both currently and in the cache database,
            -- but the timestamp has changed, so we need to check the hash.
            newHash <- getHash
            -- caching let !_ = unsafePerformIO $ when (dbHash /= newHash) $ putStrLn (show ("checkChanged.These: hash mismatch", fp))
            -- caching let !_ = unsafePerformIO $ when (dbHash == newHash) $ putStrLn (show ("checkChanged.These: hit hash", fp))
            pure (Map.singleton fp (newTimestamp, newHash), All (dbHash == newHash))

  pure (CacheInfo newInfo, getAll isUpToDate)

-- | Remove any modules from the given set from the cache database; used when
-- they failed to build.
removeModules :: Set ModuleName -> CacheDb -> CacheDb
removeModules = flip Map.withoutKeys

-- | A pseudo input file in a module's entry saying: the module's own files are up to date, but it was
-- skipped because a dependency failed, so its dependencies' exports must be re-checked next build.
-- 'checkChanged' never returns it, so it's cleared whenever the module's entry is refreshed.
recheckKey :: FilePath
recheckKey = "\0needs-recheck"

markNeedsRecheck :: ModuleName -> CacheDb -> CacheDb
markNeedsRecheck = Map.adjust (CacheInfo . Map.insert recheckKey (UTCTime (ModifiedJulianDay 0) 0, ContentHash (0, 0)) . unCacheInfo)

needsRecheck :: ModuleName -> CacheDb -> Bool
needsRecheck mn = maybe False (Map.member recheckKey . unCacheInfo) . Map.lookup mn

-- | 1. Any path that is beneath our current working directory will be
-- stored as a normalised relative path
-- 2. Any path that isn't will be stored as an absolute path
normaliseForCache :: FilePath -> FilePath -> FilePath
normaliseForCache basePath fp =
    if FilePath.isRelative fp then
      FilePath.normalise fp
    else
      let relativePath = FilePath.makeRelative basePath fp in
      if FilePath.isRelative relativePath then
        FilePath.normalise relativePath
      else
        -- If the path is still absolute after trying to make it
        -- relative to the base that means it is not underneath
        -- the base path
        FilePath.normalise fp

-- | Pairs up the entries of two maps by key, keeping the keys only one of them has.
alignMaps :: Ord k => Map k a -> Map k b -> Map k (These a b)
alignMaps = Map.merge (Map.mapMissing (const This)) (Map.mapMissing (const That)) (Map.zipWithMatched (const These))
