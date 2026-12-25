-- |
-- Module:      Data.Ternary.Contravariant
-- Description: Definitions from Data.Contravariant adapted to Ternary
-- Copyright:   (c) 2026 Peter Trško
-- License:     BSD3
--
-- Maintainer:  peter.trsko@gmail.com
-- Stability:   experimental
-- Portability: GHC specific language extensions.
--
-- __TL;DR:__ Definitions from "Data.Contravariant" adapted to `Ternary`.
module Data.Ternary.Contravariant
    (
    -- $top-level

    -- * Importing
    -- $importing

    -- * Predicate
      Predicate(..)

    -- * Equivalence
    , Equivalence(..)
    , defaultEquivalence
    , comparisonEquivalence

    )
  where

import Data.Eq (Eq, (==), )
import Data.Function (on, )
import Data.Functor ((<$>), (<&>), )
import Data.Functor.Contravariant
    ( Comparison(Comparison)
    , Contravariant(contramap)
    , Op(Op)
    , )
import Data.Int (Int64, )
import Data.Monoid (Monoid, )
import Data.Ord (Ordering(EQ), comparing, )
import Data.Semigroup (Semigroup, )

import Algebra.Heyting (Heyting, )
import Algebra.Lattice
    ( BoundedJoinSemiLattice
    , BoundedMeetSemiLattice
    , Lattice
    , Meet(Meet)
    , )
import Test.QuickCheck qualified as QuickCheck
    ( Arbitrary(arbitrary, shrink)
    , CoArbitrary
    , Gen
    )

import Data.Ternary.Internal.Compat (type List, )
import Data.Ternary.Internal.Core (Ternary(IsBool), )


-- $top-level
--
-- #top-level#
--
-- "Data.Contravariant" provides `Equivalence` and `Predicate`, however, they
-- use the `Data.Bool.Bool` type. This module provides alternative to these
-- that use `Ternary` instead.

-- ----------------------------------------------------------------------------

-- $importing
--
-- #importing#
--
-- Definitions from "Data.Contravariant" conflict with definitions provided in
-- this module. For that reason it's important to make sure that the correct
-- ones are used. This can be achieved by multiple ways. We list few common
-- cases here:
--
-- 1.  Use qualified import list. There are multiple ways to accomplish this,
--     the following is just one of the possibilities, but it's the recommended
--     one:
--
--     @
--     {-\# LANGUAGE [ImportQualifiedPost](https://ghc.gitlab.haskell.org/ghc/doc/users_guide/exts/import_qualified_post.html) \#-}
--     import "Data.Contravariant" ({-explicit import list-})
--     import "Data.Ternary.Contravariant" qualified as Ternary {-explicit import list can be used-}
--     @
--
-- 2.  Explicit import lists. Once again multiple possibilities here, but they
--     generally fall within the following:
--
--     @
--     import "Data.Contravariant" ({-explicit import list omitting conflicting definitions-})
--     import "Data.Ternary.Contravariant" {-explicit import list can be used-}
--     @
--
-- 3.  Import with hidden imports. This is not recommended approach as it can
--     be fragile. If used then it is recommended to use explicit import list
--     for definitions from this module, it makes it a lot less fragile:
--
--     @
--     import "Data.Contravariant" hiding ({-list of conflicting definitions-})
--     import "Data.Contravariant.Ternary" ({-explicit import list-})
--     @

-- ----------------------------------------------------------------------------

-- | Predicate, as defined here, is a function that takes an argument and
-- returns a ternary logical value. There is also
-- `Data.Functor.Contravariant.Predicate` in the "Data.Functor.Contravariant"
-- module that uses two-value logic.
--
-- === Contravariant functor:
--
-- A @Predicate@ is a `Contravariant` functor, because `contramap` can be
-- defined as:
--
-- @
-- `contramap` :: (b -> a) -> (`Predicate` a -> `Predicate` b)
-- `contramap` f (`Predicate` g) = `Predicate` (g `Data.Function..` f)
-- @
--
-- === Semigroup and Monoid:
--
-- The `Semigroup` @(`Data.Semigroup.<>`)@ operation is defined as logical
-- conjunction @(`Algebra.Lattice./\`)@ also known as meet (greatest lower
-- bound) using lattice terminology. This also corresponds to `Data.Bool.Bool`s
-- `Data.Bool.&&` operation when restricted to only `Data.Ternary.False` and
-- `Data.Ternary.True`. In other words:
--
-- @
-- `Predicate` f `Data.Semigroup.<>` `Predicate` g = `Predicate` \\x ->
--     f x `Algebra.Lattice./\` g x
-- @
--
-- The Monoid `Data.Monoid.mempty` value is defined as a value always returning
-- `Algebra.Lattice.top`, which is a neutral element of
-- @(`Algebra.Lattice./\`)@. For `Ternary` this is the `Data.Ternary.True`
-- value:
--
-- @
-- `Data.Monoid.mempty` = `Predicate` \\_ ->
--     `Algebra.Lattice.top` -- same as `Data.Ternary.True`
-- @
newtype Predicate a = Predicate
    { getPredicate :: a -> Ternary
    -- ^ Access the underlying predicate function.
    }
  deriving newtype Lattice
  deriving newtype (BoundedMeetSemiLattice, BoundedJoinSemiLattice)
  deriving newtype Heyting
  deriving Contravariant
    -- ^ See documentation of the `Predicate` data type.
    via Op Ternary
  deriving
    ( Semigroup
    -- ^ See documentation of the `Predicate` data type.
    , Monoid
    -- ^ See documentation of the `Predicate` data type.
    )
    via a -> Meet Ternary

instance QuickCheck.CoArbitrary a => QuickCheck.Arbitrary (Predicate a) where
    arbitrary :: QuickCheck.Gen (Predicate a)
    arbitrary = Predicate <$> QuickCheck.arbitrary

    shrink :: Predicate a -> List (Predicate a)
    shrink (Predicate p) = Predicate <$> QuickCheck.shrink p

-- | Represents an equivalence relation.
--
-- === Properties:
--
-- [Reflexivity]:
--     @
--     `getEquivalence` f a a = `Data.Ternary.True`
--     @
--
-- [Symmetry]:
--     @
--     `getEquivalence` f a b = `getEquivalence` f b a
--     @
--
-- [Transitivity]:
--     If @`getEquivalence` f a b@ and @`getEquivalence` f b c@ are both
--     `Data.Ternary.True` then so is @`getEquivalence` f a c@.
--
-- === Contravariant functor:
--
-- An @Equivalence@ is a `Contravariant` functor, because `contramap` can be
-- defined as:
--
-- @
-- `contramap` :: (b -> a) -> (`Equivalence` a -> `Equivalence` b)
-- `contramap` f (`Equivalence` g) = `Equivalence` (g \``on`\` f)
-- @
--
-- === Semigroup and Monoid:
--
-- The `Semigroup` @(`Data.Semigroup.<>`)@ operation is defined as logical
-- conjunction @(`Algebra.Lattice./\`)@ also known as meet (greatest lower
-- bound) using lattice terminology. This also corresponds to `Data.Bool.Bool`s
-- `Data.Bool.&&` operation when restricted to only `Data.Ternary.False` and
-- `Data.Ternary.True`. In other words:
--
-- @
-- `Equivalence` f `Data.Semigroup.<>` `Equivalence` g = `Equivalence` \\x y ->
--     f x y `Algebra.Lattice./\` g x y
-- @
--
-- The Monoid `Data.Monoid.mempty` value is defined as a value always returning
-- `Algebra.Lattice.top`, which is a neutral element of
-- @(`Algebra.Lattice./\`)@. For `Ternary` this is the `Data.Ternary.True`
-- value:
--
-- @
-- `Data.Monoid.mempty` = `Predicate` \\_ _ ->
--     `Algebra.Lattice.top` -- same as `Data.Ternary.True`
-- @
newtype Equivalence a = Equivalence
    { getEquivalence :: a -> a -> Ternary
    -- ^ Access the underlying equivalence function.
    }
  deriving newtype Lattice
  deriving newtype (BoundedMeetSemiLattice, BoundedJoinSemiLattice)
  deriving newtype Heyting
  deriving
    ( Semigroup
    -- ^ See documentation of the `Equivalence` data type.
    , Monoid
    -- ^ See documentation of the `Equivalence` data type.
    )
    via a -> a -> Meet Ternary

-- | See documentation of the `Equivalence` data type.
instance Contravariant Equivalence where
    contramap :: (b -> a) -> (Equivalence a -> Equivalence b)
    contramap f (Equivalence g) = Equivalence (g `on` f)

instance QuickCheck.CoArbitrary a => QuickCheck.Arbitrary (Equivalence a) where
    arbitrary :: QuickCheck.Gen (Equivalence a)
    arbitrary = do
        QuickCheck.arbitrary @(a -> Int64) <&> \f ->
            Equivalence \x y ->
                IsBool (comparing f x y == EQ)

-- | Check for equivalence with `Data.Ternary.eq`.
--
-- === WARNING:
--
-- The `Eq` instances for `Prelude.Double` and `Prelude.Float` violate
-- reflexivity for @NaN@.
defaultEquivalence :: Eq a => Equivalence a
defaultEquivalence = Equivalence \x y -> IsBool (x == y)

-- | Convert a `Comparison` into an `Equivalence` using
-- @(\``Data.Ternary.eq`\` `EQ`)@.
comparisonEquivalence :: Comparison a -> Equivalence a
comparisonEquivalence (Comparison p) = Equivalence \x y -> IsBool (p x y == EQ)
