module Language.PureScript.Label (Label(..)) where

import Prelude
import GHC.Generics (Generic)
import Control.DeepSeq (NFData)
import Data.Binary (Binary(..))
import Data.Monoid ()
import Data.String (IsString(..))

import Language.PureScript.PSString (PSString)
import Language.PureScript.Interning (Intern(..))

-- |
-- Labels are used as record keys and row entry names. Labels newtype PSString
-- because records are indexable by PureScript strings at runtime.
--
newtype Label = Label { runLabel :: PSString }
  deriving (Show, Eq, Ord, IsString, Semigroup, Monoid, Generic)

instance NFData Label
instance Intern Label

instance Binary Label where
  put (Label t) = put t
  get = Label <$> get
