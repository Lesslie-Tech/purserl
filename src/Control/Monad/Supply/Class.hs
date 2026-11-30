-- |
-- A class for monads supporting a supply of fresh names
--

module Control.Monad.Supply.Class where

import Prelude

import Control.Monad (unless)
import Control.Monad.RWS (MonadState(..), MonadTrans(..), RWST)
import Control.Monad.Reader (ReaderT)
import Control.Monad.State (StateT)
import Control.Monad.State.Strict qualified as Strict
import Control.Monad.Supply (SupplyT(..))
import Control.Monad.Writer (WriterT)
import Control.Monad.Writer.Strict qualified as Strict
import Data.Text (Text, pack)

class Monad m => MonadSupply m where
  fresh :: m Integer
  peek :: m Integer
  default fresh :: (MonadTrans t, MonadSupply n, m ~ t n) => m Integer
  fresh = lift fresh
  default peek :: (MonadTrans t, MonadSupply n, m ~ t n) => m Integer
  peek = lift peek

instance Monad m => MonadSupply (SupplyT m) where
  fresh = SupplyT $ do
    n <- get
    put $! n + 1
    return n
  peek = SupplyT get

instance MonadSupply m => MonadSupply (ReaderT r m)
instance MonadSupply m => MonadSupply (StateT s m)
instance MonadSupply m => MonadSupply (Strict.StateT s m)
instance (Monoid w, MonadSupply m) => MonadSupply (WriterT w m)
instance (Monoid w, MonadSupply m) => MonadSupply (Strict.WriterT w m)
instance (Monoid w, MonadSupply m) => MonadSupply (RWST r w s m)

freshName :: MonadSupply m => m Text
freshName = fmap (("$" <> ) . pack . show) fresh

bumpToNextRoundNumber :: Monad m => MonadSupply m => m ()
bumpToNextRoundNumber =
  do
    let stepSize = 10
    n <- peek
    unless ((n `div` stepSize) * stepSize == n) $ do
      _ <- freshName
      bumpToNextRoundNumber
