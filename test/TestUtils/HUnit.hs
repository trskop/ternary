-- |
-- Module:      TestUtils.HUnit
-- Description: Utilities for tasty-hunit
-- Copyright:   (c) 2023-2026 Peter Trško
-- License:     BSD3
--
-- Maintainer:  peter.trsko@gmail.com
-- Stability:   experimental
-- Portability: GHC specific language extensions.
--
-- __TL;DR__ Utilities for tasty-hunit.
module TestUtils.HUnit
    ( testGroupWith
    , testCaseWith
    , expectedButGotError
    , assertExpectedButGot
    )
  where

import Data.List qualified as List (null, )
import Data.Semigroup ((<>), )
import Data.String (String, )
import Text.Show (Show, show, )

import Data.Ternary.Internal.Compat (type List, )

import Test.Tasty (TestName, TestTree, testGroup, )
import Test.Tasty.HUnit (Assertion, HasCallStack, assertFailure, testCase, )


testGroupWith :: (a -> TestName) -> a -> (a -> List TestTree) -> TestTree
testGroupWith toName = \x f -> testGroup (toName x) (f x)

testCaseWith :: (a -> TestName) -> a -> (a -> Assertion) -> TestTree
testCaseWith toName = \x f -> testCase (toName x) (f x)

-- | Intentionally avoiding usage of `Show` so that tere is more flexibility in
-- designing the final message.
expectedButGotError
    :: String
    -- ^ Preface
    -> String
    -- ^ Expected
    -> String
    -- ^ Actual
    -> String
expectedButGotError preface expected actual =
    (if List.null preface then "" else preface <> "\n")
    <>   "expected: " <> expected
    <> "\n but got: " <> actual

-- | Variant of `assertFailure` that uses `expectedButGotError` to construct
-- the error message.
assertExpectedButGot
    :: (HasCallStack, Show a)
    => String
    -> a
    -- ^ Expected
    -> a
    -- ^ Actual
    -> Assertion
assertExpectedButGot preface expected actual =
    assertFailure (expectedButGotError preface (show expected) (show actual))
