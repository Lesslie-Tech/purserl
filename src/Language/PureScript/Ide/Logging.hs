{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}

-- | The logging of the IDE server: a small stand-in for the parts of monad-logger it used. A message is a level and
-- some text, printed as @[Level] text@; it carries no source location.
module Language.PureScript.Ide.Logging
       ( LogLevel(..)
       , MonadLogger(..)
       , LoggingT
       , NoLoggingT(..)
       , runLogger
       , logDebugN
       , logInfoN
       , logWarnN
       , logErrorN
       , logOtherN
       , logPerf
       , displayTimeSpec
       , labelTimespec
       ) where

import Protolude

import Control.Monad.Trans.Class (MonadTrans)
import Data.Text qualified as T
import Language.PureScript.Ide.Types (IdeLogLevel(..))
import System.Clock (Clock(..), TimeSpec, diffTimeSpec, getTime, toNanoSecs)
import System.IO (hFlush)
import Text.Printf (printf)

data LogLevel = LevelDebug | LevelInfo | LevelWarn | LevelError | LevelOther Text
  deriving (Eq, Show)

class Monad m => MonadLogger m where
  logAt :: LogLevel -> Text -> m ()

-- | Logs through a function given when it is run.
newtype LoggingT m a = LoggingT (ReaderT (LogLevel -> Text -> IO ()) m a)
  deriving newtype (Functor, Applicative, Monad, MonadIO, MonadTrans)

-- | Throws every message away.
newtype NoLoggingT m a = NoLoggingT { runNoLoggingT :: m a }
  deriving newtype (Functor, Applicative, Monad, MonadIO)

instance MonadIO m => MonadLogger (LoggingT m) where
  logAt level msg = LoggingT (ReaderT (\logFn -> liftIO (logFn level msg)))

instance Monad m => MonadLogger (NoLoggingT m) where
  logAt _ _ = pure ()

instance MonadLogger m => MonadLogger (ReaderT r m) where
  logAt level = lift . logAt level

instance MonadLogger m => MonadLogger (ExceptT e m) where
  logAt level = lift . logAt level

logDebugN, logInfoN, logWarnN, logErrorN :: MonadLogger m => Text -> m ()
logDebugN = logAt LevelDebug
logInfoN = logAt LevelInfo
logWarnN = logAt LevelWarn
logErrorN = logAt LevelError

logOtherN :: MonadLogger m => LogLevel -> Text -> m ()
logOtherN = logAt

-- | Prints the messages the level asks for on stdout.
runLogger :: MonadIO m => IdeLogLevel -> LoggingT m a -> m a
runLogger logLevel' (LoggingT action) = runReaderT action output
  where
    output level msg
      | wanted level = do
          putText ("[" <> levelName level <> "] " <> msg)
          hFlush stdout
      | otherwise = pure ()
    wanted level = case logLevel' of
      LogAll -> True
      LogDefault -> not (level == LevelOther "perf" || level == LevelDebug)
      LogNone -> False
      LogDebug -> level /= LevelOther "perf"
      LogPerf -> level == LevelOther "perf"
    levelName = \case
      LevelDebug -> "Debug"
      LevelInfo -> "Info"
      LevelWarn -> "Warn"
      LevelError -> "Error"
      LevelOther name -> name

labelTimespec :: Text -> TimeSpec -> Text
labelTimespec label duration = label <> ": " <> displayTimeSpec duration

logPerf :: (MonadIO m, MonadLogger m) => (TimeSpec -> Text) -> m t -> m t
logPerf format f = do
  start <- liftIO (getTime Monotonic)
  result <- f
  end <- liftIO (getTime Monotonic)
  logOtherN (LevelOther "perf") (format (diffTimeSpec start end))
  pure result

displayTimeSpec :: TimeSpec -> Text
displayTimeSpec ts =
  T.pack (printf "%0.2f" (fromIntegral (toNanoSecs ts) / 1000000 :: Double)) <> "ms"
