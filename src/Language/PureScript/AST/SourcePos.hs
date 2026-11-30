{-# LANGUAGE DeriveAnyClass #-}
-- |
-- Source position information
--
module Language.PureScript.AST.SourcePos where

import Prelude

import Control.DeepSeq (NFData)
import Data.Binary (Binary(..))
import Data.Text (Text)
import GHC.Generics (Generic)
import Language.PureScript.Comments (Comment)
import Language.PureScript.Interning (Intern(..))
import Language.PureScript.Json (ToJSON(..), object, (.=))
import Data.Text qualified as T
import System.FilePath (makeRelative)

-- | Source annotation - position information and comments.
data SourceAnn = SourceAnn {-# UNPACK #-} !SourceSpan ![Comment]
  deriving (Show, Eq, Ord, Generic, NFData)

instance Intern SourceAnn

-- Positions and comments are deliberately not needed for cache correctness:
-- keep the actual bytes out of the file rather than encoding then
-- discarding.
instance Binary SourceAnn where
  put _ = pure ()
  get = pure NullSourceAnn

safst (SourceAnn a _) = a
sasnd (SourceAnn _ b) = b

-- | Source position information
data SourcePos = SourcePos
  { sourcePosLine :: {-# UNPACK #-} !Int
    -- ^ Line number
  , sourcePosColumn :: {-# UNPACK #-} !Int
    -- ^ Column number
  } deriving (Show, Eq, Ord, Generic, NFData)

instance Intern SourcePos

instance Binary SourcePos where
  put _ = pure ()
  get = pure (SourcePos 0 0)

displaySourcePosShort :: SourcePos -> Text
displaySourcePosShort sp =
  T.pack (show (sourcePosLine sp)) <>
    ":" <> T.pack (show (sourcePosColumn sp))

instance ToJSON SourcePos where
  toJSON SourcePos{..} =
    toJSON [sourcePosLine, sourcePosColumn]

data SourceSpan = SourceSpan
  { spanName :: {-# UNPACK #-} !Text
    -- ^ Source name
  , spanStart :: {-# UNPACK #-} !SourcePos
    -- ^ Start of the span
  , spanEnd :: {-# UNPACK #-} !SourcePos
    -- ^ End of the span
  } deriving (Eq, Ord, Generic, NFData)

instance Intern SourceSpan

instance Binary SourceSpan where
  put _ = pure ()
  get = pure NullSourceSpan

instance Show SourceSpan where
  show NullSourceSpan = "s0"
  show _ = "ss"

displayStartEndPosShort :: SourceSpan -> Text
displayStartEndPosShort sp =
  displaySourcePosShort (spanStart sp) <> " - " <>
  displaySourcePosShort (spanEnd sp)

displaySourceSpan :: FilePath -> SourceSpan -> Text
displaySourceSpan relPath sp =
  T.pack (makeRelative relPath (T.unpack $ spanName sp)) <> ":" <>
    displayStartEndPosShort sp

instance ToJSON SourceSpan where
  toJSON SourceSpan{..} =
    object [ "name"  .= spanName
             , "start" .= spanStart
             , "end"   .= spanEnd
             ]

internalModuleSourceSpan :: T.Text -> SourceSpan
internalModuleSourceSpan name = SourceSpan name (SourcePos 0 0) (SourcePos 0 0)

nullSourceSpan :: SourceSpan
nullSourceSpan = internalModuleSourceSpan ""

nullSourceAnn :: SourceAnn
nullSourceAnn = SourceAnn nullSourceSpan []

pattern NullSourceSpan :: SourceSpan
pattern NullSourceSpan = SourceSpan "" (SourcePos 0 0) (SourcePos 0 0)

pattern NullSourceAnn :: SourceAnn
pattern NullSourceAnn = SourceAnn NullSourceSpan []

nonEmptySpan :: SourceAnn -> Maybe SourceSpan
nonEmptySpan (SourceAnn NullSourceSpan _) = Nothing
nonEmptySpan (SourceAnn ss _) = Just ss

widenSourceSpan :: SourceSpan -> SourceSpan -> SourceSpan
widenSourceSpan NullSourceSpan b = b
widenSourceSpan a NullSourceSpan = a
widenSourceSpan (SourceSpan n1 s1 e1) (SourceSpan n2 s2 e2) =
  SourceSpan n (min s1 s2) (max e1 e2)
  where
  n | n1 == ""  = n2
    | otherwise = n1

widenSourceAnn :: SourceAnn -> SourceAnn -> SourceAnn
widenSourceAnn (SourceAnn s1 _) (SourceAnn s2 _) = SourceAnn (widenSourceSpan s1 s2) []
