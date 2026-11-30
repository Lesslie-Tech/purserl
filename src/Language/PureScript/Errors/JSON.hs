{-# LANGUAGE RecordWildCards #-}

module Language.PureScript.Errors.JSON where

import Prelude

import Data.List.NonEmpty qualified as NEL
import qualified System.Console.ANSI as ANSI
import Data.Text (Text)
import Data.Text qualified as T

import Language.PureScript qualified as P
import Language.PureScript.Json (ToJSON(..), object, (.=))

data ErrorPosition = ErrorPosition
  { startLine :: Int
  , startColumn :: Int
  , endLine :: Int
  , endColumn :: Int
  } deriving (Show, Eq, Ord)

data ErrorSuggestion = ErrorSuggestion
  { replacement :: Text
  , replaceRange :: Maybe ErrorPosition
  } deriving (Show, Eq)

data JSONError = JSONError
  { position :: Maybe ErrorPosition
  , message :: String
  , errorCode :: Text
  , errorLink :: Text
  , filename :: Maybe String
  , moduleName :: Maybe Text
  , suggestion :: Maybe ErrorSuggestion
  , allSpans :: [P.SourceSpan]
  } deriving (Show, Eq)

data JSONResult = JSONResult
  { warnings :: [JSONError]
  , errors :: [JSONError]
  } deriving (Show, Eq)

instance ToJSON ErrorPosition where
  toJSON ErrorPosition{..} = object
    [ "startLine" .= startLine
    , "startColumn" .= startColumn
    , "endLine" .= endLine
    , "endColumn" .= endColumn
    ]

instance ToJSON ErrorSuggestion where
  toJSON ErrorSuggestion{..} = object
    [ "replacement" .= replacement
    , "replaceRange" .= replaceRange
    ]

instance ToJSON JSONError where
  toJSON JSONError{..} = object
    [ "position" .= position
    , "message" .= T.pack message
    , "errorCode" .= errorCode
    , "errorLink" .= errorLink
    , "filename" .= fmap T.pack filename
    , "moduleName" .= moduleName
    , "suggestion" .= suggestion
    , "allSpans" .= allSpans
    ]

instance ToJSON JSONResult where
  toJSON JSONResult{..} = object
    [ "warnings" .= warnings
    , "errors" .= errors
    ]

toJSONErrors :: Maybe (ANSI.ColorIntensity, ANSI.Color) -> Bool -> P.Level -> [(FilePath, Text)] -> P.MultipleErrors -> [JSONError]
toJSONErrors maybeCodeColor verbose level files = map (toJSONError maybeCodeColor verbose level files) . P.runMultipleErrors

toJSONError :: Maybe (ANSI.ColorIntensity, ANSI.Color) -> Bool -> P.Level -> [(FilePath, Text)] -> P.ErrorMessage -> JSONError
toJSONError maybeCodeColor verbose level files e =
  JSONError (toErrorPosition <$> fmap NEL.head spans)
            (P.renderBox (P.prettyPrintSingleError (P.PPEOptions maybeCodeColor verbose level False mempty files) (P.stripModuleAndSpan e)))
            (P.errorCode e)
            (P.errorDocUri e)
            (T.unpack . P.spanName <$> fmap NEL.head spans)
            (P.runModuleName <$> P.errorModule e)
            (toSuggestion e)
            (maybe [] NEL.toList spans)
  where
  spans :: Maybe (NEL.NonEmpty P.SourceSpan)
  spans = P.errorSpan e

  toErrorPosition :: P.SourceSpan -> ErrorPosition
  toErrorPosition ss =
    ErrorPosition (P.sourcePosLine   (P.spanStart ss))
                  (P.sourcePosColumn (P.spanStart ss))
                  (P.sourcePosLine   (P.spanEnd   ss))
                  (P.sourcePosColumn (P.spanEnd   ss))
  toSuggestion :: P.ErrorMessage -> Maybe ErrorSuggestion
  toSuggestion em =
    case P.errorSuggestion $ P.unwrapErrorMessage em of
      Nothing -> Nothing
      Just s -> Just $ ErrorSuggestion (suggestionText s) (toErrorPosition <$> P.suggestionSpan em)

  suggestionText (P.ErrorSuggestion s) = s
