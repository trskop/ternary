-- |
-- Module:      Tests.Data.Ternary.Foldable
-- Description: Unit tests for Data.Ternary.Foldable module
-- Copyright:   (c) 2026 Peter Trško
-- License:     BSD3
--
-- Maintainer:  peter.trsko@gmail.com
-- Stability:   experimental
-- Portability: GHC specific language extensions.
--
-- __TL;DR__ Unit tests for "Data.Ternary.Foldable" module.
module Tests.Data.Ternary.Foldable
    ( tests
    )
  where

import Data.Bool qualified as Bool (pattern False, pattern True, )
import Data.Int (Int, )

import Test.Tasty (TestTree, {-testGroup,-} )
--import Test.Tasty.HUnit ((@?=), testCase, )
import Test.Tasty.QuickCheck ({-(.&&.), (===),-} testProperty, )

import Data.Ternary.Foldable (null, )
import Data.Ternary.Internal.Compat (type List, )
import Data.Ternary.Internal.Core (Ternary(IsBool), )


tests :: List TestTree
tests =
    [ testProperty "null xs = IsBool b" \(xs :: List Int) ->
        case null xs of
            IsBool{} -> Bool.True
            _ -> Bool.False

    ]
