{-# LANGUAGE OverloadedStrings #-}

module TestErlCaseCodegen (spec) where

import Prelude

import Data.Text (Text)
import Data.Text qualified as T
import Test.Hspec (Spec, describe, expectationFailure, it, shouldSatisfy)
import TestErlPatternOperators (compileUser)

expectErlang :: [Text] -> [Text] -> [Text] -> IO ()
expectErlang body present absent =
  compileUser body >>= \case
    Left err -> expectationFailure (T.unpack err)
    Right erl -> do
      mapM_ (\e -> erl `shouldSatisfy` T.isInfixOf e) present
      mapM_ (\e -> erl `shouldSatisfy` (not . T.isInfixOf e)) absent

spec :: Spec
spec = describe "Case expressions in Erlang" $ do
  it "keeps a function matching its parameter as one case, not one clause per alternative" $
    expectErlang
      [ "data T = A | B | C",
        "f :: T -> Int",
        "f A = 1",
        "f B = 2",
        "f C = 3"
      ]
      ["{ c } ->"]
      ["f({ a }) ->", "f({ b }) ->"]

  it "names no variable an alternative doesn't use" $
    expectErlang
      [ "data T = A | B Int",
        "f :: T -> Int -> Int",
        "f t n = case t of",
        "  A -> n",
        "  B _ -> 0"
      ]
      ["{ b, _ } ->"]
      []

  it "has no fall-through function for a guard that cannot fall through" $
    expectErlang
      [ "f :: Boolean -> Int",
        "f b = case b of",
        "  true | true -> 1",
        "  _ -> 2"
      ]
      []
      ["Cont@", "Fallback"]

  it "calls no function with a dummy argument for the alternatives after a pattern guard" $
    expectErlang
      [ "data M = N | J Int",
        "k :: M -> M -> Int",
        "k x y",
        "  | J a <- x, J b <- y = a",
        "  | J a <- x = a",
        "  | N <- y = 1",
        "  | true = 0"
      ]
      []
      ["(true)"]

  it "continues with the next alternative's body when a guard fails and it matches the same pattern" $
    expectErlang
      [ "data S = A Boolean | B",
        "data P = Q | R",
        "f :: S -> P -> Int",
        "f (A _) p | R <- p = 1",
        "f (A _) _ = 2",
        "f B _ = 3"
      ]
      []
      ["Cont@", "Fallback"]

  it "binds no variable for a scrutinee that only guards use or that nothing uses" $
    expectErlang
      [ "data U = U",
        "f :: Boolean -> Boolean -> Int",
        "f a b = case U of",
        "  _ | a -> 1",
        "    | b -> 2",
        "    | true -> 3"
      ]
      []
      ["CaseOf@"]

  it "has no function for a constructor, a use that applies it to too few fields is a fun" $
    expectErlang
      [ "data P = P Int String | Q",
        "newtype N = N Int",
        "bare :: Int -> String -> P",
        "bare = P",
        "partial :: Int -> String -> P",
        "partial x = P x",
        "full :: Int -> String -> P",
        "full x y = P x y",
        "wrapped :: Int -> N",
        "wrapped = N",
        "local :: Int -> P",
        "local x = (\\g -> g \"s\") (P x)"
      ]
      ["{ p, V@", "{ p, A_x, "]
      ["'P'()", "'Q'()", "'N'()", "'P'/0", "'N'/0", "{ p, fun"]
