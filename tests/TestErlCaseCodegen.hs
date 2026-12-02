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

  it "makes a local function that is always applied a fun taking all its arguments, with no curried calls" $
    expectErlang
      [ "dropAll :: List Int -> List Int -> List Int",
        "dropAll a0 b0 = go a0 b0",
        "  where",
        "  go a b = case a of",
        "    _ : t -> go t b",
        "    _ -> b"
      ]
      ["fun C_go(D_a, E_b) ->", "C_go(F_t, E_b)"]
      ["@fi", "@f =", ")("]

  it "makes a local function that calls itself a named fun when it is also passed on" $
    expectErlang
      [ "apply :: (List Int -> List Int) -> List Int -> List Int",
        "apply f x = f x",
        "escapes :: List Int -> List Int",
        "escapes l = apply go l",
        "  where",
        "  go x = case x of",
        "    _ : t -> go t",
        "    _ -> x"
      ]
      ["fun "]
      ["@fi", "@f ="]

  it "keeps mutually recursive local functions apart from the rest" $
    expectErlang
      [ "isEmpty :: List Int -> Boolean",
        "isEmpty l0 = ev l0",
        "  where",
        "  ev l = case l of",
        "    _ : t -> od t",
        "    _ -> true",
        "  od l = case l of",
        "    _ : t -> ev t",
        "    _ -> false"
      ]
      ["@fi"]
      []

  it "evaluates the expression of a wildcard let binding and drops one that has nothing to evaluate" $
    expectErlang
      [ "spin :: Int -> Int",
        "spin n = spin n",
        "call :: Int -> Int",
        "call x =",
        "  let _ = spin x",
        "  in x",
        "check :: Int -> Int",
        "check x =",
        "  let _ = case x of",
        "        0 -> spin x",
        "        _ -> x",
        "  in x",
        "twice :: Int -> Int",
        "twice x =",
        "  let",
        "    _ = spin x",
        "    _ = spin (spin x)",
        "  in x",
        "nothing :: Int -> Int",
        "nothing x =",
        "  let _ = x",
        "  in x"
      ]
      [ "call(A_x) ->\n  spin(A_x),\n  A_x",
        "check(A_x) ->\n  case A_x of\n    0 ->\n      spin(A_x);",
        "twice(A_x) ->\n  spin(A_x),\n  spin(spin(A_x)),\n  A_x",
        "nothing(A_x) ->\n  A_x."
      ]
      []
