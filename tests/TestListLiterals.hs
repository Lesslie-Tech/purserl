module TestListLiterals (spec) where

import Prelude

import Data.Map qualified as M
import Data.Text qualified as T

import Language.PureScript qualified as P
import Language.PureScript.AST.Literals (Literal(..))
import Language.PureScript.CST qualified as CST
import Language.PureScript.CoreFn (Ann, Bind(..), Binder(..), CaseAlternative(..), Expr(..), Module(..))
import Language.PureScript.Names (runIdent)

import Test.Hspec (Spec, context, expectationFailure, shouldSatisfy, specify)

-- | Compile a module named @List@, so that it defines the list type
-- a list literal denotes, and return its renamed CoreFn.
compileToCoreFn :: [T.Text] -> IO (Either P.MultipleErrors (Module Ann))
compileToCoreFn body =
  case sequence $ CST.parseFromFile "Test.purs" (T.unlines (header <> body)) of
    Left parseError ->
      pure $ Left (CST.toMultipleErrors "Test.purs" parseError)
    Right (_warnings, m) -> do
      let filePathMap = M.singleton (P.getModuleName m) (Left P.RebuildAlways)
          makeActions = P.buildMakeActions ".test_modules/list-literals" filePathMap M.empty False Nothing
      (result, _) <- P.runMake P.defaultOptions $
        P.rebuildModuleTypecheck makeActions P.primEnv [] m Nothing P.UnknownRecompileReason
      pure $ P.mcrRenamed <$> result
  where
  header =
    [ "module List where"
    , "foreign import data List :: Type -> Type"
    , "foreign import data Box :: Type -> Type"
    , "idList :: forall a. List a -> List a"
    , "idList x = x"
    , "same :: forall f a. f a -> f a"
    , "same x = x"
    ]

binding :: T.Text -> Module Ann -> Maybe (Expr Ann)
binding name m = lookup name
  [ (runIdent ident, expr)
  | b <- moduleDecls m
  , (ident, expr) <- case b of
      NonRec _ i e -> [(i, e)]
      Rec bs -> [(i, e) | ((_, i), e) <- bs]
  ]

-- | Whether the literal at the heart of a binding is a list literal.
isList :: Expr Ann -> Bool
isList = \case
  Literal _ (ListLiteral _) -> True
  App _ _ arg -> isList arg
  _ -> False

expectLists :: [T.Text] -> [T.Text] -> IO ()
expectLists body names =
  compileToCoreFn body >>= \case
    Left errs -> expectationFailure $ P.prettyPrintMultipleErrors P.defaultPPEOptions errs
    Right m -> mapM_ (check m) names
  where
  check m name =
    case binding name m of
      Nothing -> expectationFailure $ "No binding " <> T.unpack name
      Just expr -> expr `shouldSatisfy` isList

-- | Whether the first pattern of every alternative of the first case in a binding is a list pattern.
patternsAreLists :: Expr Ann -> Bool
patternsAreLists = \case
  Abs _ _ e -> patternsAreLists e
  Case _ _ alts -> and [ isListBinder b | CaseAlternative (b : _) _ <- take 1 alts ]
  _ -> False
  where
  isListBinder = \case
    LiteralBinder _ (ListLiteral _) -> True
    _ -> False

expectListPatterns :: [T.Text] -> [T.Text] -> IO ()
expectListPatterns body names =
  compileToCoreFn body >>= \case
    Left errs -> expectationFailure $ P.prettyPrintMultipleErrors P.defaultPPEOptions errs
    Right m -> mapM_ (check m) names
  where
  check m name =
    case binding name m of
      Nothing -> expectationFailure $ "No binding " <> T.unpack name
      Just expr -> expr `shouldSatisfy` patternsAreLists

spec :: Spec
spec = context "List literals" $ do
  specify "a literal is a list whatever its context" $
    expectLists
      [ "pinned :: List Int"
      , "pinned = [1, 2]"
      , "arg :: List Int"
      , "arg = idList [1, 2]"
      , "viaResult :: List Int"
      , "viaResult = same [1, 2]"
      , "viaPolymorphicParam :: List Int"
      , "viaPolymorphicParam = same (same [1])"
      , "defaulted = [1, 2]"
      , "defaultedSame = same [1]"
      , "fn x = [x]"
      ]
      [ "pinned", "arg", "viaResult", "viaPolymorphicParam", "defaulted", "defaultedSame" ]

  specify "nested literals are lists too" $
    expectLists
      [ "nested :: List (List Int)"
      , "nested = [[1], [2]]"
      ]
      [ "nested" ]

  specify "a literal where another container is expected is rejected at the literal" $
    compileToCoreFn ["bad :: Box Int", "bad = same [1]"] >>= \case
      Left errs -> do
        let rendered = T.pack (P.prettyPrintMultipleErrors P.defaultPPEOptions errs)
        rendered `shouldSatisfy` T.isInfixOf "Could not match type"
        rendered `shouldSatisfy` T.isInfixOf "Test.purs:"
      Right _ -> expectationFailure "Expected `same [1] :: Box Int` to be rejected"

  specify "list patterns are list patterns whatever the scrutinee type is known to be" $
    expectListPatterns
      [ "onList :: List Int -> Int"
      , "onList [a] = a"
      , "onList _ = 0"
      , "onUnknown xs = case xs of"
      , "  [a] -> a"
      , "  _ -> 0"
      ]
      [ "onList", "onUnknown" ]

  specify "a list pattern on another container is rejected" $
    compileToCoreFn ["bad :: Box Int -> Int", "bad [a] = a", "bad _ = 0"] >>= \case
      Left errs ->
        T.pack (P.prettyPrintMultipleErrors P.defaultPPEOptions errs)
          `shouldSatisfy` T.isInfixOf "Could not match type"
      Right _ -> expectationFailure "Expected a list pattern on `Box Int` to be rejected"
