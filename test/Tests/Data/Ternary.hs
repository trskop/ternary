-- |
-- Module:      Tests.Data.Ternary
-- Description: Unit tests for Data.Ternary module
-- Copyright:   (c) 2026 Peter Trško
-- License:     BSD3
--
-- Maintainer:  peter.trsko@gmail.com
-- Stability:   experimental
-- Portability: GHC specific language extensions.
--
-- __TL;DR__ Unit tests for "Data.Ternary" module.
module Tests.Data.Ternary
    ( tests
    )
  where

import Prelude (Integer, signum, )

import Control.Applicative (pure, )
import Control.Monad qualified as Monad (unless, when, )
import Data.Bool qualified as Bool (pattern False, pattern True, not, )
import Data.Either qualified as Either (pattern Left, pattern Right, )
import Data.Eq ((/=), (==), )
import Data.Foldable (for_, )
import Data.Function ((.), on, )
import Data.Functor ((<$>), (<&>), )
import Data.Int (Int, Int16, Int32, Int64, Int8, )
import Data.List qualified as List (dropWhile, nubBy, replicate, reverse, )
import Data.List.NonEmpty (NonEmpty((:|)), )
import Data.List.NonEmpty qualified as NonEmpty (dropWhile, reverse, )
import Data.Maybe (maybe, )
import Data.Maybe qualified as Maybe (pattern Just, pattern Nothing, fromMaybe, )
import Data.Ord (Ordering(EQ, GT, LT), compare, (<), (<=), (>), (>=), )
import Data.String (String, )
import Data.Tuple (snd, )
import Text.Read (readMaybe, )
import Text.Show (show, )

import Algebra.Heyting ((<=>), (==>), neg, )
import Algebra.Lattice ((/\), (\/), bottom, top, )
import Data.Hashable (hash, )
import Test.Tasty (TestTree, testGroup, )
import Test.Tasty.HUnit ((@?=), testCase, )
import Test.Tasty.QuickCheck ((.&&.), (===), testProperty, )

import Data.Ternary
import Data.Ternary.Internal.Compat (type List, )

import TestUtils.HUnit (assertExpectedButGot, )


tests :: List TestTree
tests =
    [ testCase "Interpretation is independent of representation" do
        case False of
            False -> pure ()
            x -> assertExpectedButGot "" False x

        case True of
            True -> pure ()
            x -> assertExpectedButGot "" True x

        case Unknown of
            Unknown -> pure ()
            x -> assertExpectedButGot "" Unknown x

        case IsBool Bool.False of
            False -> pure ()
            x -> assertExpectedButGot "" False x

        case IsBool Bool.True of
            True -> pure ()
            x -> assertExpectedButGot "" True x

        -- Use of variable is because GHC is too smart and was able to detect
        -- redundant cases on its own.
        let false = MkTernary (Maybe.Just Bool.False)
        case false of
            False -> pure ()
            x -> assertExpectedButGot "" False x

        -- Use of variable is because GHC is too smart and was able to detect
        -- redundant cases on its own.
        let true = MkTernary (Maybe.Just Bool.True)
        case true of
            True -> pure ()
            x -> assertExpectedButGot "" True x

        -- Use of variable is because GHC is too smart and was able to detect
        -- redundant cases on its own.
        let unknown = MkTernary Maybe.Nothing
        case unknown of
            Unknown -> pure ()
            x -> assertExpectedButGot "" Unknown x

    , testGroup "Eq and Ord"
        [ testCase "Ord instance" do
            (False   `compare` Unknown) @?= LT
            (Unknown `compare` True)    @?= LT
            (False   `compare` True)    @?= LT

            (True    `compare` Unknown) @?= GT
            (Unknown `compare` False)   @?= GT
            (True    `compare` False)   @?= GT

            (False   `compare` False)   @?= EQ
            (Unknown `compare` Unknown) @?= EQ
            (True    `compare` True)    @?= EQ

        , testProperty "Eq and Ord instances correspond" \(x :: Ternary) ->
            (compare x x === EQ) .&&. (x == x) === Bool.True

        , testProperty "eq" \(x :: Int) y ->
            (x `eq` y) === IsBool (x == y)

        , testProperty "neq" \(x :: Int) y ->
            (x `neq` y) === IsBool (x /= y)

        , testProperty "lt" \(x :: Int) y ->
            (x `lt` y) === IsBool (x < y)

        , testProperty "le" \(x :: Int) y ->
            (x `le` y) === IsBool (x <= y)

        , testProperty "gt" \(x :: Int) y ->
            (x `gt` y) === IsBool (x > y)

        , testProperty "ge" \(x :: Int) y ->
            (x `ge` y) === IsBool (x >= y)

        ]

    , testGroup "ternary"
        [ testProperty "ternary False Unknown True = id" \x ->
            ternary False Unknown True x === x

        , testProperty "ternary 1 0 -1 = toInt . neg" \x ->
            ternary 1 0 (-1) x === toInt (neg x)

        ]

    , testGroup "isKnown"
        [ testProperty "isKnown (IsBool x)" (isKnown . IsBool)

        , testCase "isKnown Unknown" do
            Monad.when (isKnown Unknown) do
                assertExpectedButGot "'isKnown Unknown' failed" False True

        ]

    , testGroup "isUnknown"
        [ testProperty "isUnknown (IsBool x)" (Bool.not . isUnknown . IsBool)

        , testCase "isKnown Unknown" do
            Monad.unless (isUnknown Unknown) do
                assertExpectedButGot "'isUnknown Unknown' failed" True False

        ]

    , testProperty "isKnown = not . isUnknown" \(x :: Ternary) ->
        isKnown x === Bool.not (isUnknown x)

    , testProperty "alt and toMaybe correspond" \x ->
        alt x === toMaybe x

    , testGroup "Int conversion"
        [ testProperty "toInt . fromInt = signum" \x ->
            toInt (fromInt x) === signum x

        , testProperty "fromInt . toInt = id" \x ->
            fromInt (toInt x) === x

        ]

    , testGroup "Int8 conversion"
        [ testProperty "toInt8 . fromInt8 = signum" \x ->
            toInt8 (fromInt8 x) === signum x

        , testProperty "fromInt8 . toInt8 = id" \x ->
            fromInt8 (toInt8 x) === x

        ]

    , testGroup "Integral conversion"
        [ testProperty "toIntegral . fromIntegral @Int8 = signum" \x ->
            toIntegral (fromIntegral @Int8 x) === signum x

        , testProperty "fromIntegral @Int8 . toIntegral = id" \x ->
            fromIntegral @Int8 (toIntegral x) === x

        , testProperty "toIntegral . fromIntegral @Int16 = signum" \x ->
            toIntegral (fromIntegral @Int16 x) === signum x

        , testProperty "fromIntegral @Int16 . toIntegral = id" \x ->
            fromIntegral @Int16 (toIntegral x) === x

        , testProperty "toIntegral . fromIntegral @Int32 = signum" \x ->
            toIntegral (fromIntegral @Int32 x) === signum x

        , testProperty "fromIntegral @Int32 . toIntegral = id" \x ->
            fromIntegral @Int32 (toIntegral x) === x

        , testProperty "toIntegral . fromIntegral @Int64 = signum" \x ->
            toIntegral (fromIntegral @Int64 x) === signum x

        , testProperty "fromIntegral @Int64 . toIntegral = id" \x ->
            fromIntegral @Int64 (toIntegral x) === x

        , testProperty "toIntegral . fromIntegral @Int = signum" \x ->
            toIntegral (fromIntegral @Int x) === signum x

        , testProperty "fromIntegral @Int . toIntegral = id" \x ->
            fromIntegral @Int (toIntegral x) === x

        , testProperty "toIntegral . fromIntegral @Integer = signum" \x ->
            toIntegral (fromIntegral @Integer x) === signum x

        , testProperty "fromIntegral @Integer . toIntegral = id" \x ->
            fromIntegral @Integer (toIntegral x) === x

        ]

    , testGroup "Bool conversion"
        [ testProperty "toBool = \\x -> fromMaybe x . toMaybe" \x y ->
            toBool x y === Maybe.fromMaybe x (toMaybe y)

        , testProperty "toMaybe . fromBool = Just" \x ->
            toMaybe (fromBool x) === Maybe.Just x

        ]

    , testProperty "toEither" \x ->
        toEither () x === maybe (Either.Left ()) Either.Right (toMaybe x)

    , testGroup "Lattice"
        [ testCase "/\\ (logical and) truth table" do
            (False   /\ False)   @?= False
            (False   /\ Unknown) @?= False
            (False   /\ True)    @?= False
            (True    /\ False)   @?= False
            (True    /\ Unknown) @?= Unknown
            (True    /\ True)    @?= True
            (Unknown /\ False)   @?= False
            (Unknown /\ Unknown) @?= Unknown
            (Unknown /\ True)    @?= Unknown

        , testProperty "x /\\ x ≡ x" \(x :: Ternary) ->
            (x /\ x) === x

        , testProperty "x /\\ y ≡ y /\\ x" \(x :: Ternary) y ->
            (x /\ y) === (y /\ x)

        , testProperty "x /\\ (y /\\ z) ≡ (x /\\ y) /\\ z" \(x :: Ternary) y z ->
            (x /\ (y /\ z)) === ((x /\ y) /\ z)

        , testCase "\\/ (logical or) truth table" do
            (False   \/ False)   @?= False
            (False   \/ Unknown) @?= Unknown
            (False   \/ True)    @?= True
            (True    \/ False)   @?= True
            (True    \/ Unknown) @?= True
            (True    \/ True)    @?= True
            (Unknown \/ False)   @?= Unknown
            (Unknown \/ Unknown) @?= Unknown
            (Unknown \/ True)    @?= True

        , testProperty "x \\/ x ≡ x" \(x :: Ternary) ->
            (x \/ x) === x

        , testProperty "x \\/ y ≡ y \\/ x" \(x :: Ternary) y ->
            (x \/ y) === (y \/ x)

        , testProperty "x \\/ (y \\/ z) ≡ (x \\/ y) \\/ z" \(x :: Ternary) y z ->
            (x \/ (y \/ z)) === ((x \/ y) \/ z)

        , testProperty "bottom" \(x :: Ternary) ->
            (bottom \/ x     ) === x      .&&.
            (x      \/ bottom) === x      .&&.
            (bottom /\ x     ) === bottom .&&.
            (x      /\ bottom) === bottom

        , testProperty "top" \(x :: Ternary) ->
            (top \/ x  ) === top .&&.
            (x   \/ top) === top .&&.
            (top /\ x  ) === x   .&&.
            (x   /\ top) === x

        , testProperty "x /\\ (x \\/ y) = x \\/ (x /\\ y) = x" \(x :: Ternary) y ->
            let r1 = x /\ (x \/ y)
                r2 = x \/ (x /\ y)

            in  (r1 === r2) .&&. (r1 === x)
        ]

    , testGroup "Heyting algebra"
        [ testCase "x ==> y" do
            (False   ==> False)   @?= True
            (False   ==> Unknown) @?= True
            (False   ==> True)    @?= True
            (True    ==> False)   @?= False
            (True    ==> Unknown) @?= Unknown
            (True    ==> True)    @?= True
            (Unknown ==> False)   @?= Unknown
            (Unknown ==> Unknown) @?= Unknown
            (Unknown ==> True)    @?= True

        , testCase "x <=> y" do
            (False   <=> False)   @?= True
            (False   <=> Unknown) @?= Unknown
            (False   <=> True)    @?= False
            (True    <=> False)   @?= False
            (True    <=> Unknown) @?= Unknown
            (True    <=> True)    @?= True
            (Unknown <=> False)   @?= Unknown
            (Unknown <=> Unknown) @?= Unknown
            (Unknown <=> True)    @?= Unknown

        , testProperty "x ==> y = neg x \\/ y" \(x :: Ternary) y ->
            (x ==> y) === (neg x \/ y)

        , testProperty "x <=> y = (x ==> y) /\\ (y ==> x)" \(x :: Ternary) y ->
            (x <=> y) === (x ==> y) /\ (y ==> x)

        , testProperty "x `xor` y = neg (x <=> y)" \(x :: Ternary) y ->
            (x `xor` y) === neg (x <=> y)

        , testProperty "neg corresponds to not" \x ->
            neg x === MkTernary (Bool.not <$> toMaybe x)

        , testCase "neg bottom = top" do
            neg @Ternary bottom @?= top

        , testCase "neg top = bottom" do
            neg @Ternary bottom @?= top

        ]

    , testGroup "Read and Show"
        [ testCase "Show is well behaved" do
            let values =
                    [ False
                    , True
                    , Unknown
                    , IsBool Bool.False
                    , IsBool Bool.True
                    , MkTernary (Maybe.Just Bool.False)
                    , MkTernary (Maybe.Just Bool.True)
                    , MkTernary Maybe.Nothing
                    ]
            for_ values \x ->
                show x @?= toString x

        , testCase "Read is well behaved" do
            for_ [False, True, Unknown] \x ->
                readMaybe (toString x) @?= Maybe.Just x

            let values =
                    [ "IsBool Bool.False"
                    , "IsBool Bool.True"
                    , "MkTernary (Maybe.Just Bool.False)"
                    , "MkTernary (Maybe.Just Bool.True)"
                    , "MkTernary Maybe.Nothing"
                    ]
            for_ values \s -> do
                readMaybe s @?= Maybe.Nothing @Ternary

        , testProperty "readMaybe . show ≡ Just" \x ->
            readMaybe (show x) === Maybe.Just (x :: Ternary)

        ]

    , testCase "Hashable" do
        let actual = [False, Unknown, True] <&> \x -> (x, hash x)

        -- Each hash data constructor has to have its own unique hash.
        actual @?= List.nubBy ((==) `on` snd) actual

    , testGroup "firstKnown"
        [ testCase "firstKnown [] = Unknown" do
            firstKnown [] @?= Unknown

        , testProperty "firstKnown (replicate n Unknown) = Unknown" \n ->
            firstKnown (List.replicate n Unknown) === Unknown

        , testProperty "firstKnown xs" \xs ->
            firstKnown xs === case List.dropWhile isUnknown xs of
                [] -> Unknown
                y : _ -> y

        ]

    , testGroup "firstKnown1"
        [ testProperty "firstKnown1 (Unknown :| replicate n Unknown) = Unknown"
            \n -> firstKnown1 (Unknown :| List.replicate n Unknown) === Unknown

        , testProperty "firstKnown1 xs" \x xs ->
            let ys = x :| xs

            in  firstKnown1 ys === case NonEmpty.dropWhile isUnknown ys of
                    [] -> Unknown
                    y : _ -> y

        ]

    , testGroup "lastKnown"
        [ testCase "lastKnown [] = Unknown" do
            lastKnown [] @?= Unknown

        , testProperty "lastKnown (replicate n Unknown) = Unknown" \n ->
            lastKnown (List.replicate n Unknown) === Unknown

        , testProperty "lastKnown xs" \xs ->
            lastKnown xs === case List.dropWhile isUnknown (List.reverse xs) of
                [] -> Unknown
                y : _ -> y

        ]

    , testGroup "lastKnown1"
        [ testProperty "lastKnown1 (Unknown :| replicate n Unknown) = Unknown"
            \n -> lastKnown1 (Unknown :| List.replicate n Unknown) === Unknown

        , testProperty "lastKnown1 xs" \x xs ->
            let ys = x :| xs
                f = NonEmpty.dropWhile isUnknown . NonEmpty.reverse

            in  lastKnown1 ys === case f ys of
                    [] -> Unknown
                    y : _ -> y

        ]

    ]

-- | This is a reference implementation for checking things like `Show` and
-- `Read`.
toString :: Ternary -> String
toString = \case
    False   -> "False"
    True    -> "True"
    Unknown -> "Unknown"
