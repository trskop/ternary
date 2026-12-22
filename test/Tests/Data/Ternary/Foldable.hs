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

import Control.Applicative (pure, )
import Data.Bool qualified as Bool (pattern False, pattern True, )
import Data.Function (id, )
import Data.Int (Int, )

import Test.Tasty (TestTree, testGroup, )
import Test.Tasty.HUnit (testCase, )
import Test.Tasty.QuickCheck ((===), testProperty, )

import Data.Ternary (Ternary(False, True), )
import Data.Ternary qualified as Ternary (and, not, or, )
import Data.Ternary.Foldable
import Data.Ternary.Internal.Compat (type List, )
import Data.Ternary.Internal.Core (Ternary(IsBool), )

import TestUtils.HUnit (assertExpectedButGot, )


tests :: List TestTree
tests =
    [ testProperty "null xs = IsBool b" \(xs :: List Int) ->
        case null xs of
            IsBool{} -> Bool.True
            _        -> Bool.False

    , testGroup "and"
        [ testCase "and [] = True" do
            case and [] of
                True  -> pure ()
                x     -> assertExpectedButGot "" True x

        , testProperty "and [x] = True /\\ x" \x ->
            and [x] === (True `Ternary.and` x)

        , testProperty "and [x, y] = x /\\ y" \x y ->
            and [x, y] === (x `Ternary.and` y)

        , testProperty "and [x, y, z] = x /\\ y /\\ z" \x y z ->
            and [x, y, z] === (x `Ternary.and` y `Ternary.and` z)

        ]

    , testProperty "all id ≡ and" \(xs :: List Ternary) ->
        all id xs === and xs

    , testGroup "or"
        [ testCase "or []" do
            case or [] of
                False -> pure ()
                x     -> assertExpectedButGot "" False x

        , testProperty "or [x] = False \\/ x" \x ->
            or [x] === (False `Ternary.or` x)

        , testProperty "or [x, y] = x \\/ y" \x y ->
            or [x, y] === (x `Ternary.or` y)

        , testProperty "or [x, y, z] = x \\/ y \\/ z" \x y z ->
            or [x, y, z] === (x `Ternary.or` y `Ternary.or` z)

        ]

    , testProperty "any id ≡ or" \(xs :: List Ternary) ->
        any id xs === or xs

    , testProperty "not (elem x xs) ≡ notElem x xs" \x (xs :: List Ternary) ->
        -- This is checking consistency. Definitions of `elem` and `notElem`
        -- are just wrapping existing fuctions. Here we are checking that what
        -- we end up with works in three-valued logic as well.
        Ternary.not (elem x xs) === notElem x xs

    ]
