-- |
-- Module:      Data.Ternary
-- Description: Ternary variants of folds
-- Copyright:   (c) 2026 Peter Trško
-- License:     BSD3
--
-- Maintainer:  peter.trsko@gmail.com
-- Stability:   experimental
-- Portability: GHC specific language extensions.
--
-- __TL;DR:__ `Ternary` variants of folds.
module Data.Ternary.Foldable
    (
    -- $top-level
      null

    -- * Specialized folds
    , and
    , or
    , any
    , all

    -- * Searches
    , elem
    , notElem
    , find

    )
  where

import Data.Eq (Eq, )
import Data.Foldable (Foldable, foldMap, )
import Data.Foldable qualified as Foldable
import Data.Function ((.), )
import Data.Maybe (Maybe(Just, Nothing), )
import Data.Monoid qualified as Monoid (First(First, getFirst), )

import Data.Ternary.Internal.Coerce ((#.), ($#), )
import Data.Ternary.Internal.Core (Ternary(IsBool, True), )
import Data.Ternary.Monoid (All(All, getAll), Any(Any, getAny), )

{- HLINT ignore "Use if" -}


-- $top-level
--
-- #top-level#
--
-- Module "Data.Foldable" provides functions and methods of `Foldable` type
-- class that use `Data.Bool.Bool`ean. This module provides alternatives to
-- those definitions that use `Ternary` instead.

-- ----------------------------------------------------------------------------

-- | Test whether the structure is empty.
--
-- === __Special cases:__
--
-- @
-- `null` = `Data.Ternary.liftBool` "Data.Foldable".`Data.Foldable.null`
-- @
--
-- @
-- `null` = `IsBool` `.` "Data.Foldable".`Data.Foldable.null`
-- @
--
-- === Notes:
--
-- *   This definition conflicts with the function of the same name exported by
--     "Data.Foldable" (re-exported by "Prelude") and "Data.List". See
--     documentation in /Importing/ section of "Data.Ternary#importing" module
--     to understand how to resolve this.
--
-- *   This function uses the "Data.Foldable".`Data.Foldable.null` method of
--     `Foldable` so that optimised implementation for a specific structure can
--     be used.
--
-- *   Complexity is the same as the complexity of the
--     "Data.Foldable".`Data.Foldable.null` method of a specific `Foldable`
--     instance.
null :: Foldable t => t a -> Ternary
null = IsBool . Foldable.null

-- ----------------------------------------------------------------------------

-- | `and` returns the conjunction of a container of `Ternary` values. For the
-- result to be `Data.Ternary.True`, the container must be finite;
-- `Data.Ternary.False`, however, results from a `Data.Ternary.False` value
-- finitely far from the left end.
--
-- === Notes:
--
-- *   This definition conflicts with the function of the same name exported by
--     "Data.Foldable" (re-exported by "Prelude") and "Data.List". See
--     documentation in /Importing/ section of "Data.Ternary#importing" module
--     to understand how to resolve this.
--
-- *   This function uses the "Data.Foldable".`Data.Foldable.foldMap` method of
--     `Foldable` so that optimised implementation for a specific structure can
--     be used.
--
-- *   Complexity is the same as the complexity of the
--     "Data.Foldable".`Data.Foldable.foldMap` method of a specific `Foldable`
--     instance.
--
-- === __Usage examples:__
--
-- Basic usage:
--
-- >>> and []
-- True
--
-- >>> and [True]
-- True
--
-- >>> and [False]
-- False
--
-- >>> and [True, True, False]
-- False
--
-- >>> and (False : repeat True) -- Infinite list [False,True,True,True,...
-- False
--
-- >>> and (repeat True)
-- * Hangs forever *
and :: Foldable t => t Ternary -> Ternary
and = getAll #. foldMap (All $#)

-- | Determines whether all elements of the structure satisfy the predicate.
--
-- === Notes:
--
-- *   This definition conflicts with the function of the same name exported by
--     "Data.Foldable" (re-exported by "Prelude") and "Data.List". See
--     documentation in /Importing/ section of "Data.Ternary#importing" module
--     to understand how to resolve this.
--
-- *   This function uses the "Data.Foldable".`Data.Foldable.foldMap` method of
--     `Foldable` so that optimised implementation for a specific structure can
--     be used.
--
-- *   Complexity is the same as the complexity of the
--     "Data.Foldable".`Data.Foldable.foldMap` method of a specific `Foldable`
--     instance.
--
-- === __Usage examples:__
--
-- Basic usage:
--
-- >>> import Data.Ternary (gt)
-- >>> all (`gt` 3) []
-- True
--
-- >>> all (`gt` 3) [1,2]
-- False
--
-- >>> all (`gt` 3) [1,2,3,4,5]
-- False
--
-- >>> all (`gt` 3) [1..]
-- False
--
-- >>> all (`gt` 3) [4..]
-- * Hangs forever *
all :: Foldable t => (a -> Ternary) -> t a -> Ternary
all p = getAll #. foldMap (All #. p)

-- | `or` returns the disjunction of a container of `Ternary` values.  For the
-- result to be `Data.Ternary.False`, the container must be finite;
-- 'Data.Ternary.True', however, results from a `Data.Ternary.True` value
-- finitely far from the left end.
--
-- === Notes:
--
-- *   This definition conflicts with the function of the same name exported by
--     "Data.Foldable" (re-exported by "Prelude") and "Data.List". See
--     documentation in /Importing/ section of "Data.Ternary#importing" module
--     to understand how to resolve this.
--
-- *   This function uses the "Data.Foldable".`Foldable.foldMap` method of
--     `Foldable` so that optimised implementation for a specific structure can
--     be used.
--
-- *   Complexity is the same as the complexity of the
--     "Data.Foldable".`Foldable.foldMap` method of a specific `Foldable`
--     instance.
--
-- === __Usage examples:__
--
-- Basic usage:
--
-- >>> or []
-- False
--
-- >>> or [True]
-- True
--
-- >>> or [False]
-- False
--
-- >>> or [True, True, False]
-- True
--
-- >>> or (True : repeat False) -- Infinite list [True,False,False,False,...
-- True
--
-- >>> or (repeat False)
-- * Hangs forever *
or :: Foldable t => t Ternary -> Ternary
or = getAny #. foldMap (Any $#)

-- | Determines whether any element of the structure satisfies the predicate.
--
-- === Notes:
--
-- *   This definition conflicts with the function of the same name exported by
--     "Data.Foldable" (re-exported by "Prelude") and "Data.List". See
--     documentation in /Importing/ section of "Data.Ternary#importing" module
--     to understand how to resolve this.
--
-- *   This function uses the "Data.Foldable".`Data.Foldable.foldMap` method of
--     `Foldable` so that optimised implementation for a specific structure can
--     be used.
--
-- *   Complexity is the same as the complexity of the
--     "Data.Foldable".`Data.Foldable.foldMap` method of a specific `Foldable`
--     instance.
--
-- === __Usage examples:__
--
-- Basic usage:
--
-- >>> any (`gt` 3) []
-- False
--
-- >>> any (`gt` 3) [1,2]
-- False
--
-- >>> any (`gt` 3) [1,2,3,4,5]
-- True
--
-- >>> any (`gt` 3) [1..]
-- True
--
-- >>> any (`gt` 3) [0, -1..]
-- * Hangs forever *
any :: Foldable t => (a -> Ternary) -> t a -> Ternary
any p = getAny #. foldMap (Any #. p)

-- ----------------------------------------------------------------------------

-- | Does the element occur in the structure? See also documentation of
-- `notElem` function.
--
-- === Properties:
--
-- @
-- `elem` x xs = `Algebra.Heyting.neg` (x \``notElem`\` xs)
-- @
--
-- === __Special cases:__
--
-- @
-- elem = `Data.Ternary.liftBool2` "Data.Foldable".`Data.Foldable.elem`
-- @
--
-- === Notes:
--
-- *   This definition conflicts with the function of the same name exported by
--     "Data.Foldable" (re-exported by "Prelude") and "Data.List". See
--     documentation in /Importing/ section of "Data.Ternary#importing" module
--     to understand how to resolve this.
--
-- *   Function `elem` is often used in infix form: @x \``elem`\` xs@
--
-- *   This function uses the "Data.Foldable".`Data.Foldable.elem` method of
--     `Foldable`, which means that optimised implementation for a specific
--     structure is used automatically.
--
-- *   Complexity is the same as the complexity of the
--     "Data.Foldable".`Data.Foldable.elem` method of a specific `Foldable`
--     instance.
elem :: (Foldable t, Eq a) => a -> t a -> Ternary
elem x = IsBool . Foldable.elem x

-- | Does the element __not occur__ in the structure? See also documentation of
-- `elem` function.
--
-- === Properties:
--
-- @
-- `notElem` x xs = `Algebra.Heyting.neg` (x \``elem`\` xs)
-- @
--
-- === __Special cases:__
--
-- @
-- `notElem` = `Data.Ternary.liftBool2` "Data.Foldable".`Data.Foldable.notElem`
-- @
--
-- === Notes:
--
-- *   This definition conflicts with the function of the same name exported by
--     "Data.Foldable" (re-exported by "Prelude") and "Data.List". See
--     documentation in /Importing/ section of "Data.Ternary#importing" module
--     to understand how to resolve this.
--
-- *   Function `notElem` is often used in infix form: @x \``notElem`\` xs@
--
-- *   This function uses the "Data.Foldable".`Data.Foldable.notElem` which is
--     built using "Data.Foldable".`Data.Foldable.elem` method of `Foldable`.
--     That means that optimised implementation for a specific structure is
--     used automatically.
--
-- *   Complexity is the same as the complexity of the
--     "Data.Foldable".`Data.Foldable.elem` method of a specific `Foldable`
--     instance.
notElem :: (Foldable t, Eq a) => a -> t a -> Ternary
notElem x = IsBool . Foldable.notElem x

infix 4 `elem`, `notElem`

-- | The `find` function takes a predicate and a structure and returns the
-- leftmost element of the structure matching the predicate, or `Nothing` if
-- there is no such element.
--
-- === Properties:
--
-- @
-- `find` p = "Data.Foldable".`Data.Foldable.find` (`Data.Ternary.toBool` "Data.Bool".`Data.Bool.False` . p)
-- @
--
-- === Notes:
--
-- *   This definition conflicts with the function of the same name exported by
--     "Data.Foldable" and "Data.List". See documentation in /Importing/
--     section of "Data.Ternary#importing" module to understand how to resolve
--     this.
--
-- *   This function uses the "Data.Foldable".`Data.Foldable.foldMap` method of
--     `Foldable`, which means that optimised implementation for a specific
--     structure is used automatically.
--
-- *   Complexity is the same as the complexity of the
--     "Data.Foldable".`Data.Foldable.foldMap` method of a specific `Foldable`
--     instance.
--
-- === __Usage Examples:__
--
-- Basic usage:
--
-- >>> find (`gt` 42) [0, 5..]
-- Just 45
--
-- >>> find (`gt` 12) [1..7]
-- Nothing
find :: Foldable t => (a -> Ternary) -> t a -> Maybe a
find p = Monoid.getFirst . Foldable.foldMap \x -> Monoid.First case p x of
    True -> Just x
    _    -> Nothing
