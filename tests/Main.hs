{-# LANGUAGE DoAndIfThenElse #-}

module Main (main) where

import Prelude

import Test.Hspec

import TestAst qualified
import TestCst qualified
import TestEmptyClassDictElision qualified
import TestDiscard qualified
import TestListLiterals qualified
import TestPatternOperators qualified
import TestErlCaseCodegen qualified
import TestErlPatternOperators qualified
import TestErlFlatten qualified
import TestErlAliases qualified
import TestErlApplySpine qualified
import TestErlHeadMatches qualified
import TestErlIsSymbol qualified
import TestErlMapLookup qualified
import TestErlInstanceArity qualified
import TestErlUncurriedOnly qualified
import TestHierarchy qualified
import TestIde qualified
import TestMake qualified
import TestOperatorChain qualified
import TestUnify qualified
import TestGraph qualified

import System.IO (hSetEncoding, stdout, stderr, utf8)

main :: IO ()
main = do
  hSetEncoding stdout utf8
  hSetEncoding stderr utf8

  hspec $ do
    describe "cst" TestCst.spec
    describe "ast" TestAst.spec
    describe "ide" TestIde.spec
    describe "make" TestMake.spec
    describe "operator chains" TestOperatorChain.spec
    describe "unify" TestUnify.spec
    describe "empty class dict elision" TestEmptyClassDictElision.spec
    describe "discard" TestDiscard.spec
    describe "list literals" TestListLiterals.spec
    describe "pattern operators" TestPatternOperators.spec
    describe "erl pattern operators" TestErlPatternOperators.spec
    describe "erl case codegen" TestErlCaseCodegen.spec
    describe "erl flatten" TestErlFlatten.spec
    describe "erl aliases" TestErlAliases.spec
    describe "erl apply spine" TestErlApplySpine.spec
    describe "erl head matches" TestErlHeadMatches.spec
    describe "erl is symbol" TestErlIsSymbol.spec
    describe "erl map lookup" TestErlMapLookup.spec
    describe "erl instance arity" TestErlInstanceArity.spec
    describe "erl uncurried only" TestErlUncurriedOnly.spec
    describe "hierarchy" TestHierarchy.spec
    describe "graph" TestGraph.spec
