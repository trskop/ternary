-- |
-- Module:      Data.Ternary.Monoid
-- Description: Ternary wrappers that form Monoids
-- Copyright:   (c) 2026 Peter Trško
-- License:     BSD3
--
-- Maintainer:  peter.trsko@gmail.com
-- Stability:   experimental
-- Portability: GHC specific language extensions.
--
-- __TL;DR:__ `Ternary` wrappers that form `Monoid`s.
module Data.Ternary.Monoid
    (
    -- $top-level

    -- * Ternary wrappers
    -- $ternary-wrappers
      All(..)
    , Any(..)

    -- * Maybe wrappers
    -- $maybe-wrappers
    , toFirst
    , fromFirst
    , toLast
    , fromLast
    )
  where

import Prelude (Bounded, Integral)

import Data.Bool (Bool, )
import Data.Coerce (coerce, )
import Data.Data (Data, )
import Data.Eq (Eq, )
import Data.Function ((.), )
import Data.Monoid (Monoid(mempty), )
import Data.Monoid qualified as Monoid
    ( First(First, getFirst)
    , Last(Last, getLast)
    )
import Data.Ord (Ord, )
import Data.Semigroup (Semigroup((<>), stimes), stimesIdempotentMonoid, )
import GHC.Generics (Generic, )
import Text.Read (Read, )
import Text.Show (Show, )

import Control.DeepSeq (NFData, )
import Data.Hashable (Hashable, )
import Test.QuickCheck qualified as QuickCheck
    ( Arbitrary
    , CoArbitrary
    , Function(function)
    , functionMap
    )
import Test.QuickCheck.Function (type (:->), )

import Data.Ternary.Internal.Coerce (($#), )
import Data.Ternary.Internal.Core (Ternary(False, MkTernary, True))
import Data.Ternary.Internal.Core qualified as Ternary (and, or, toMaybe, )


-- $top-level
--
-- #top-level#
--
-- Module "Data.Monoid" provides data types referenced to as \"`Bool`ean
-- wrappers\" and \"`Data.Maybe.Maybe` wrappers\" that are just wrapped `Bool`
-- values with a specific logical operation used as `<>` and neutral element as
-- `mempty`.

-- ----------------------------------------------------------------------------

-- $ternary-wrappers
--
-- #ternary-wrappers#
--
-- Alternative definitions of `All` and `Any` that use `Ternary` instead of
-- `Bool`. Some functions defined in "Data.Ternary.Foldable" module are using
-- these.
--
-- "Algebra.Lattice" provides a different approach that can be more flexible
-- when switching between two-valued and three-valued logic. The following list
-- describes the difference in approach:
--
-- * @"Algebra.Lattice".`Algebra.Lattice.Meet` `Ternary`@ as `All` and
--
-- * @"Algebra.Lattice".`Algebra.Lattice.Join` `Ternary`@ as `Any`.

-- ----------------------------------------------------------------------------

-- | `Ternary` monoid under conjunction @(`Algebra.Lattice./\`)@ \/
-- @"Data.Ternary".`Data.Ternary.and`@.
--
-- @
-- `All` x `<>` `All` y = `All` (x \`"Data.Ternary".`Data.Ternary.and`\` y)
-- @
--
-- === Notes:
--
-- *   This definition conflicts with the `Data.Monoid.All` exported by
--     "Data.Monoid". See documentation in /Importing/ section of
--     "Data.Ternary#importing" module to understand how to resolve this.
--
-- === __Usage Examples:__
--
-- >>> All True <> mempty <> All False
-- All {getAll = False}
--
-- >>> mconcat (map (\x -> All (even x)) [2,4,6,7,8])
-- All {getAll = False}
--
-- >>> All True <> mempty
-- All {getAll = True}
newtype All = All
    { getAll :: Ternary
    -- ^ Access the underlying `Ternary` value.
    }
  deriving stock (Data, Generic, Read, Show)
  deriving newtype (Bounded, Eq, Ord)
  deriving newtype (NFData)
  deriving newtype (Hashable)
  deriving newtype (QuickCheck.Arbitrary, QuickCheck.CoArbitrary)

instance QuickCheck.Function All where
    function :: (All -> b) -> (All :-> b)
    function = QuickCheck.functionMap getAll All

instance Semigroup All where
    (<>) :: All -> All -> All
    (<>) = coerce Ternary.and

    stimes :: Integral a => a -> All -> All
    stimes = stimesIdempotentMonoid

instance Monoid All where
    mempty :: All
    mempty = All True

-- | `Ternary` monoid under disjunction @(`Algebra.Lattice.\/`)@ \/
-- @"Data.Ternary".`Data.Ternary.or`@.
--
-- @
-- `Any` x `<>` `Any` y = `Any` (x \`"Data.Ternary".`Data.Ternary.or`\` y)
-- @
--
-- === Notes:
--
-- *   This definition conflicts with the `Data.Monoid.Any` exported by
--     "Data.Monoid". See documentation in /Importing/ section of
--     "Data.Ternary#importing" module to understand how to resolve this.
--
-- === __Usage Examples:__
--
-- >>> Any True <> mempty <> Any False
-- Any {getAny = True}
--
-- >>> mconcat (map (\x -> Any (even x)) [2,4,6,7,8])
-- Any {getAny = True}
--
-- >>> Any False <> mempty
-- Any {getAny = False}
newtype Any = Any
    { getAny :: Ternary
    -- ^ Access the underlying `Ternary` value.
    }
  deriving stock (Generic, Read, Show)
  deriving newtype (Bounded, Eq, Ord)
  deriving newtype (NFData)
  deriving newtype (Hashable)
  deriving newtype (QuickCheck.Arbitrary, QuickCheck.CoArbitrary)

instance QuickCheck.Function Any where
    function :: (Any -> b) -> (Any :-> b)
    function = QuickCheck.functionMap getAny Any

instance Semigroup Any where
    (<>) :: Any -> Any -> Any
    (<>) = coerce Ternary.or

    stimes :: Integral a => a -> Any -> Any
    stimes = stimesIdempotentMonoid

instance Monoid Any where
    mempty :: Any
    mempty = Any False

-- ----------------------------------------------------------------------------

-- $maybe-wrappers
--
-- #maybe-wrappers#
--
-- Data types `Monoid.First` and `Monoid.Last` are both wrappers for
-- @`Data.Maybe.Maybe` a@. `Ternary` itself can be represented as
-- @`Data.Maybe.Maybe` `Bool`@ giving raise to @`Monoid.First` `Bool`@ and
-- @`Monoid.Last` `Bool`@. Definitions provided in here provide easy conversion
-- between these representations.

-- | /O(1)/ Convert `Ternary` value into (monoid) `Monoid.First` value.
--
-- === Conversion table:
--
-- > ---------|--------------------
-- >  x       | toFirst x
-- > ---------|--------------------
-- >  False   | First (Just False)
-- >  Unknown | First Nothing
-- >  True    | First (Just True)
-- > ---------|--------------------
--
-- === Properties:
--
-- @
-- `fromFirst` `.` `toFirst`   = `Data.Function.id`
-- `toFirst`   `.` `fromFirst` = `Data.Function.id`
-- @
--
-- === __Usage examples:__
--
-- >>> import Data.Bool qualified as Bool
-- >>> import Data.Monoid qualified as Monoid
-- >>> import Data.Maybe qualified as Maybe
-- >>> toFirst True
-- Monoid.First (Maybe.Just Bool.True)
-- >>> toFirst Unknown
-- Monoid.First Maybe.Nothing
toFirst :: Ternary -> Monoid.First Bool
toFirst = (Monoid.First . Ternary.toMaybe $#)

-- | /O(1)/ Convert (monoid) `Monoid.First` value into `Ternary` value.
--
-- See documentation of `toFirst` for more information.
--
-- === Properties:
--
-- @
-- `fromFirst` `.` `toFirst`   = `Data.Function.id`
-- `toFirst`   `.` `fromFirst` = `Data.Function.id`
-- @
--
-- === __Usage examples:__
--
-- >>> import Data.Bool qualified as Bool
-- >>> import Data.Monoid qualified as Monoid
-- >>> fromFirst (Monoid.First Nothing)
-- Unknown
-- >>> fromFirst Monoid.mempty
-- Unknown
-- >>> fromFirst (Monoid.First Bool.True)
-- True
fromFirst :: Monoid.First Bool -> Ternary
fromFirst = (MkTernary . Monoid.getFirst $#)

-- | /O(1)/ Convert `Ternary` value into (monoid) `Monoid.Last` value.
--
-- === Conversion table:
--
-- > ---------|-------------------
-- >  x       | toLast x
-- > ---------|-------------------
-- >  False   | Last (Just False)
-- >  Unknown | Last Nothing
-- >  True    | Last (Just True)
-- > ---------|-------------------
--
-- === Properties:
--
-- @
-- `fromLast` `.` `toLast`   = `Data.Function.id`
-- `toLast`   `.` `fromLast` = `Data.Function.id`
-- @
--
-- === __Usage examples:__
--
-- >>> import Data.Bool qualified as Bool
-- >>> import Data.Monoid qualified as Monoid
-- >>> import Data.Maybe qualified as Maybe
-- >>> toLast True
-- Monoid.Last (Maybe.Just Bool.True)
-- >>> toLast Unknown
-- Monoid.Last Maybe.Nothing
toLast :: Ternary -> Monoid.Last Bool
toLast = (Monoid.Last . Ternary.toMaybe $#)

-- | /O(1)/ Convert (monoid) `Monoid.Last` value into `Ternary` value.
--
-- See documentation of `toLast` for more information.
--
-- === Properties:
--
-- @
-- `fromLast` `.` `toLast`   = `Data.Function.id`
-- `toLast`   `.` `fromLast` = `Data.Function.id`
-- @
--
-- === __Usage examples:__
--
-- >>> import Data.Bool qualified as Bool
-- >>> import Data.Monoid qualified as Monoid
-- >>> fromLast (Monoid.Last Nothing)
-- Unknown
-- >>> fromLast Monoid.mempty
-- Unknown
-- >>> fromLast (Monoid.Last Bool.True)
-- True
fromLast :: Monoid.Last Bool -> Ternary
fromLast = (MkTernary . Monoid.getLast $#)
