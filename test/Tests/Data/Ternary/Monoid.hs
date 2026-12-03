-- |
-- Module:      Tests.Data.Ternary.Monoid
-- Description: Unit tests for Data.Ternary module
-- Copyright:   (c) 2026 Peter Trško
-- License:     BSD3
--
-- Maintainer:  peter.trsko@gmail.com
-- Stability:   experimental
-- Portability: GHC specific language extensions.
--
-- __TL;DR__ Unit tests for "Data.Ternary.Monoid" module.
module Tests.Data.Ternary.Monoid
    ( tests
    )
  where

import Data.Bool (Bool, )
import Data.Monoid qualified as Monoid
    ( First(First, getFirst)
    , Last(Last, getLast)
    , )

import Test.Tasty (TestTree, testGroup, )
--import Test.Tasty.HUnit ((@?=), testCase, )
import Test.Tasty.QuickCheck ((===), testProperty, )

import Data.Ternary (Ternary, fromMaybe, toMaybe, )
import Data.Ternary.Internal.Compat (type List, )
import Data.Ternary.Monoid


tests :: List TestTree
tests =
    [ testGroup "fromFirst / toFirst"
        [ testProperty "fromFirst = fromMaybe . getFirst" \(x :: Monoid.First Bool) ->
            fromFirst x === fromMaybe (Monoid.getFirst x)

        , testProperty "toFirst = First . toMaybe" \(x :: Ternary) ->
            toFirst x === Monoid.First (toMaybe x)

        ]

    , testGroup "fromLast / toLast"
        [ testProperty "fromLast = fromMaybe . getLast" \(x :: Monoid.Last Bool) ->
            fromLast x === fromMaybe (Monoid.getLast x)

        , testProperty "toLast = Last . toMaybe" \(x :: Ternary) ->
            toLast x === Monoid.Last (toMaybe x)

        ]

    ]
