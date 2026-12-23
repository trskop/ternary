-- |
-- Module:      Data.Ternary
-- Description: Versatile implementation of three-valued logic
-- Copyright:   (c) 2026 Peter Trško
-- License:     BSD3
--
-- Maintainer:  peter.trsko@gmail.com
-- Stability:   experimental
-- Portability: GHC specific language extensions.
--
-- __TL;DR:__ Versatile implementation of /three-valued logic/ that can be used
-- as a drop-in replacement for the standard `Bool` type.
module Data.Ternary
    (
    -- $top-level

    -- * Importing
    -- $importing

    -- ** Importing when @Bool@ is in scope
    -- $importing-with-bool-as-default

    -- ** Importing when @Bool@ is /not/ in scope
    -- $importing-with-ternary-as-default

    -- * Constructors and pattern synonyms
    -- $constructors-and-pattern-synonyms
      Ternary(False, True, Unknown, IsBool, MkTernary)

    -- * Basic operations
    -- $basic-operations
    , ternary
    , unTernary
    , fromBool, toBool
    , fromMaybe, toMaybe

    , isKnown, isUnknown

    -- * Ordering
    -- $ordering

    -- * Enum and Bounded
    -- $enum-and-bounded

    -- * Show and Read
    -- $show-and-read

    -- * Three-valued logical operations
    -- $logic-operations
    , and, (&&)
    , or, (||)
    , not
    , xor

    -- * Overloaded Boolean
    -- $overloaded-boolean

    -- * Folding
    -- $foldable
    , firstKnown
    , firstKnown1
    , lastKnown
    , lastKnown1

    -- * Ternary wrappers that form Monoids
    -- $monoids

    -- * Interoperability
    -- $interoperability

    -- ** Equality
    , eq
    , neq

    -- ** Ordering
    , lt, le
    , gt, ge

    -- ** Maybe
    , isNothing
    , isJust

    -- ** Either
    , isLeft
    , isRight

    -- ** Conditional execution of applicative expressions
    , when, unless
    , unknowable, known
    , guard

    -- * Conversion
    -- $conversion

    -- ** Convert to and from Bool
    , liftBool
    , liftBool2

    -- ** Convert to and from Int and generic Integral values
    , fromInt
    , toInt
    , fromInt8
    , toInt8
    , fromIntegral
    , toIntegral

    -- ** Convert to and from Ordering
    -- $ordering-conversion

    -- ** Convert to and from other representations
    -- $conversion-between-representations
    , alt
    , toEither
    , toFree
    , toWide
    , toLevitated
    , fromZeroHalfOne
    , toZeroHalfOne

    -- * Data format encoding
    -- | #data-encoding#

    -- ** JSON encoding
    -- $json-encoding

    -- ** Dhall encoding
    -- $dhall-encoding

    -- ** Binary encoding
    -- $binary-encoding

    -- * Usage examples
    -- $usage-examples

    -- ** Alternative names and newtypes
    -- $alternative-names-and-newtypes

    -- ** Command-line options
    -- $command-line-options

    -- * See also
    -- $see-also
    )
  where

import Prelude (Integer, Integral(toInteger), )

import Control.Applicative (Alternative, Applicative, empty, pure, )
import Data.Bool (Bool, )
import Data.Bool qualified as Bool (Bool(False, True), )
import Data.Either (Either(Left, Right), )
import Data.Eq (Eq, (/=), (==), )
import Data.Foldable (Foldable, foldMap, )
import Data.Foldable1 (Foldable1, foldMap1, )
import Data.Function (id, )
import Data.Int (Int, Int16, Int32, Int64, Int8, )
import Data.Maybe (Maybe(Nothing), )
import Data.Monoid qualified as Monoid (Alt, Ap, First(First), Last(Last), )
import Data.Ord (Ord(compare), Ordering(EQ, GT, LT), (<), (<=), (>), (>=), )

import Algebra.Heyting.Free qualified as Heyting (Free(Bottom, Var, Top), )
import Algebra.Lattice.Levitated qualified as Lattice (Levitated, )
import Algebra.Lattice.Levitated qualified as Lattice.Levitated
    ( Levitated(Bottom, Levitate, Top)
    , )
import Algebra.Lattice.Wide qualified as Lattice (Wide, )
import Algebra.Lattice.Wide qualified as Lattice.Wide
    ( Wide(Bottom, Middle, Top)
    , )
import Algebra.Lattice.ZeroHalfOne (ZeroHalfOne(Half, One, Zero), )

import Data.Ternary.Internal.Core
    ( Ternary(False, IsBool, MkTernary, True, Unknown)
    , and
    , fromInt
    , fromInt8
    , not
    , or
    , toInt
    , toInt8
    , toMaybe
    , xor
    )
import Data.Ternary.Internal.Compat (type List, )
import Data.Ternary.Internal.Coerce ((#.), )
import Data.Ternary.Monoid qualified as Monoid
    ( fromFirst
    , fromLast
    , toFirst
    , toLast
    )

{- HLINT ignore "Avoid lambda" -}
{- HLINT ignore "Redundant lambda" -}


-- $top-level
--
-- #top-level#
--
-- [/Three-valued logic/](https://en.wikipedia.org/wiki/Three-valued_logic) is
-- a logic that has three distinct logical values instead of the standard two
-- like `Bool` has. The meaning, and axioms, of various three-valued logics may
-- differ slightly, see [the /Three-valued logical operations/ section
-- ](#logic-operations) for details on what is provided. This implementation
-- recognises the following logical values:
--
-- [`False`, `True`]:
--     Truth values with the same meaning as the values of the `Bool` type.
--
-- [`Unknown`]:
--     Representing unknown, unknowable, undecidable, or irrelevant value.
--
-- The above values, as well as their encoding, is not the only way how
-- three-valued logic can be constructed. For alternative representations see
-- [the /Constructors and pattern synonyms/ section
-- ](#constructors-and-pattern-synonyms) and [the /Conversion/ section
-- ](#conversion).

-- ----------------------------------------------------------------------------

-- $importing
--
-- #importing#
--
-- This module is designed with a mixed import in mind. What it means is that
-- some definitions are imported qualified and others not.

-- $importing-with-bool-as-default
--
-- #importing-with-bool-as-default#
--
-- By default Haskell modules import "Prelude" module that includes definitions
-- from "Data.Bool" including `Bool` type and its constructors.
--
-- @
-- import "Algebra.Heyting" (`Algebra.Heyting.Heyting`((`Algebra.Heyting.==>`), `Algebra.Heyting.neg`), )
-- import "Algebra.Lattice" (`Algebra.Lattice.Lattice`((`Algebra.Lattice./\`), (`Algebra.Lattice.\/`)), )
-- import "Data.Ternary" (`Ternary`(`MkTernary`), `ternary`, {-…-})
-- import "Data.Ternary" qualified as Ternary
--     ( pattern `False`, pattern `True`, pattern `Unknown`
--     , pattern `IsBool`
--     , `fromBool`, `toBool`
--     , `isKnown`, `isUnknown`
--     , {-…-}
--     {-…-}
--     , )
-- @
--
-- The above means that:
--
-- *   `Data.Bool.False` and `Data.Bool.True` from "Data.Bool" will
--     not conflict with @Ternary.`False`@ and @Ternary.`True`@.
--
-- *   Functions and values that, by default, do not make it explic that they
--     are operating on ternary values are made to be explicit about it:
--
--     @
--     Ternary.`False`, Ternary.`True`, Ternary.`Unknown` :: `Ternary`
--     Ternary.`IsBool`, Ternary.`fromBool` :: `Bool` -> `Ternary`
--     Ternary.`toBool` :: `Bool` -> `Ternary` -> `Bool`
--     Ternary.`isKnown`, Ternary.`isUnknown` :: `Ternary` -> `Bool`
--     {-…-}
--     @

-- $importing-with-ternary-as-default
--
-- #importing-with-ternary-as-default#
--
-- In case of using ternary logic as default, we can use:
--
-- *   Explicit "Prelude" imports and either import only necessary definitions
--     or hide conflicting ones, like `Bool`. Example of the later:
--
--     @
--     import "Prelude" hiding (`Bool`(`Data.Bool.False`, `Data.Bool.True`), {-…-})
--     @
--
-- *   Use [@NoImplicitPrelude@ language extension
--     ](https://ghc.gitlab.haskell.org/ghc/doc/users_guide/exts/rebindable_syntax.html)
--     and import everything explicitly from their proper modules.
--
-- In either case we can then use explicit imports to use `Ternary` as the
-- default logic:
--
-- @
-- import "Data.Bool" (`Bool`, )
-- import "Data.Bool" qualified as Bool (pattern `Data.Bool.False`, pattern `Data.Bool.True`)
-- import "Algebra.Heyting" (`Algebra.Heyting.Heyting`((`Algebra.Heyting.==>`), `Algebra.Heyting.neg`), )
-- import "Algebra.Lattice" (`Algebra.Lattice.Lattice`((`Algebra.Lattice./\`), (`Algebra.Lattice.\/`)), )
-- import "Data.Ternary"
--     ( `Ternary`(`False`, `MkTernary`, `True`, `Unknown`)
--     , `ternary`
--     , {-…-}
--     {-…-}
--     , )
-- import "Data.Ternary" qualified as Ternary ({-…-})
-- @

-- ----------------------------------------------------------------------------

-- $constructors-and-pattern-synonyms
--
-- #constructors-and-pattern-synonyms#
--
-- There are three representations, complete sets of data constructors and
-- pattern synonyms, that are natively supported by the `Ternary` data type:
--
-- [`False`, `Unknown`, `True`]:
--     Complete set of pattern synonyms:
--
--     @
--     pattern `False` :: `Ternary`
--     pattern `Unknown` :: `Ternary`
--     pattern `True` :: `Ternary`
--     @
--
--     Usage examples:
--
--     @
--     \\case
--         `False`   -> {-…-}
--         `Unknown` -> {-…-}
--         `True`    -> {-…-}
--     @
--
--     See also:
--
--     * `ternary`
--     * `unTernary`
--
-- [`IsBool`, `Unknown`]:
--     Complete set of pattern synonyms:
--
--     @
--     pattern `IsBool` :: `Bool` -> `Ternary`
--     pattern `Unknown` :: `Ternary`
--     @
--
--     Usage examples:
--
--     @
--     \\case
--         `IsBool` b -> {-…-} -- where b :: `Bool`
--         `Unknown`  -> {-…-}
--     @
--
--     >>> :set -XImportQualifiedPost
--     >>> import Data.Bool qualified as Bool
--     >>> [IsBool Bool.False, Unknown, IsBool Bool.True]
--     [False,Unknown,True]
--
--     See also:
--
--     * `toBool`
--     * `fromBool`
--     * `unTernary`
--
-- [`MkTernary`]:
--     Complete set of pattern synonyms:
--
--     @
--     pattern `MkTernary` :: `Maybe` `Bool` -> `Ternary`
--     @
--
--     Usage examples:
--
--     @
--     \\case
--         `MkTernary` (`Data.Maybe.Just` b) -> {-…-} -- where b :: `Bool`
--         `MkTernary` `Data.Maybe.Nothing`  -> {-…-}
--     @
--
--     >>> :set -XImportQualifiedPost
--     >>> import Data.Bool qualified as Bool
--     >>> import Data.Maybe (Maybe(Just, Nothing))
--     >>> [MkTernary (Just Bool.False), MkTernary Nothing, MkTernary (Just Bool.True)]
--     [False,Unknown,True]
--
--     See also:
--
--     * `toMaybe`
--     * `fromMaybe`

-- ----------------------------------------------------------------------------

-- $ordering
--
-- #ordering#
--
-- Ordering of `Ternary` is defined as follows:
--
-- @
-- `False` `Data.Ord.<` `Unknown` `Data.Ord.<` `True`
-- @
--
-- The above has been chosen to correspond with the following representations:
--
-- @
-- -1   `Data.Ord.<` 0    `Data.Ord.<` +1
-- `Zero` `Data.Ord.<` `Half` `Data.Ord.<` `One`
-- `LT`   `Data.Ord.<` `EQ`   `Data.Ord.<` `GT`
-- @
--
-- Be aware that @`Maybe` `Bool`@ has different ordering than `Ternary`:
--
-- @
-- `Data.Maybe.Nothing`                < `Data.Maybe.Just` `Data.Bool.False`        < `Data.Maybe.Just` `Data.Bool.True`
-- @
--
-- @
-- `MkTernary` (`Data.Maybe.Just` `Data.Bool.False`) < `MkTernary` `Data.Maybe.Nothing` < `MkTernary` (`Data.Maybe.Just` `Data.Bool.True`)
-- @

-- ----------------------------------------------------------------------------

-- $enum-and-bounded
--
-- #enum-and-bounded#
--
-- `Prelude.Enum` mapping is different from what `toInt` provides. To
-- understand how the `Prelude.Enum` type class behaves and how it differs from
-- other representations see the following tables:
--
-- > --------------|------------|---------        -----------|------------
-- >  x :: Ternary | fromEnum x | toInt x          x :: Bool | fromEnum x
-- > --------------|------------|---------        -----------|------------
-- >  False        | 0          | -1               False     | 0
-- >  Unknown      | 1          |  0               True      | 1
-- >  True         | 2          | +1              -----------|------------
-- > --------------|------------|---------
--
-- Relationship between the lattice abstraction `Algebra.Lattice.BoundedLattice`
-- (combination of `Algebra.Lattice.BoundedMeetSemiLattice` and
-- `Algebra.Lattice.BoundedJoinSemiLattice`) and `Prelude.Bounded`:
--
-- > ----------|----------------|-------
-- >  Bounded  | BoundedLattice | value
-- > ----------|----------------|-------
-- >  minBound | bottom         | False
-- >  maxBound | top            | True
-- > ----------|----------------|-------

-- ----------------------------------------------------------------------------

-- $show-and-read
--
-- #show-and-read#
--
-- Both `Text.Show.Show` and `Text.Read.Read` instances focus on only the
-- @\"False\"@, @\"Unknown\"@ and @\"True\"@ values. This is intentional as all
-- the other representations are considered implementation details and future
-- versions may use a different ones.
--
-- > --------------|-----------
-- >  x :: Ternary | show x
-- > --------------|-----------
-- >  False        | "False"
-- >  Unknown      | "Unknown"
-- >  True         | "True"
-- > --------------|-----------
--
-- > --------------------------|------------------------------
-- >  s :: String              | readMaybe s :: Maybe Ternary
-- > --------------------------|------------------------------
-- >  "False"                  | Just "False"
-- >  "Unknown"                | Just "Unknown"
-- >  "True"                   | Just "True"
-- > --------------------------|------------------------------
-- >  "IsBool False"           | Nothing
-- >  "IsBool True"            | Nothing
-- > --------------------------|------------------------------
-- >  "MkTernary (Just False)" | Nothing
-- >  "MkTernary Nothing"      | Nothing
-- >  "MkTernary (Just True)"  | Nothing
-- > --------------------------|------------------------------
-- >  _ {-everything else-}    | Nothing
-- > --------------------------|------------------------------
--
-- == __Usage examples:__
--
-- >>> (show False, show Unknown, show True)
-- ("False", "Unknown", "True"
--
-- >>> :set -XImportQualifiedPost
-- >>> import Data.Bool qualified as Bool
-- >>> (show (IsBool Bool.False), show Unknown, show (IsBool Bool.True))
-- ("False", "Unknown", "True")
--
-- >>> :set -XImportQualifiedPost
-- >>> import Data.Bool qualified as Bool
-- >>> import Data.Maybe (Maybe(Just, Nothing))
-- >>> (show (MkTernary (Just Bool.False)), show (MkTernary Nothing), show (MkTernary (Just Bool.True)))
-- ("False", "Unknown", "True")

-- ----------------------------------------------------------------------------

-- $logic-operations
--
-- #logic-operations#
--
-- The following operations use [lattice abstraction
-- ](https://en.wikipedia.org/wiki/Lattice_%28order%29) and [Heyting algebra
-- ](https://en.wikipedia.org/wiki/Heyting_algebra) (also known as
-- pseudo-[Boolean algebra
-- ](https://en.wikipedia.org/wiki/Boolean_algebra_%28structure%29) or
-- intuitionistic logic alternative to Boolean algebra). Big advantage of this
-- approach is that it doesn't conflict with the definitions in "Data.Bool"
-- while still being compatible with it. See documentation in
-- [/Overloaded boolean/ section](#overloaded-boolean) for how this can be
-- leveraged.
--
-- [`Algebra.Lattice.Lattice`]:
--     `Algebra.Lattice./\` (meet operation as well as logical AND),
--     `Algebra.Lattice.\/` (join operation as well as logical OR)
--
--     Specialised versions of these operations exist:
--
--     * @(`&&`)@ \/ `and` for logical AND
--
--     * @(`||`)@ \/ `or` for logical OR
--
--     The above operations also conflict with operations from "Data.Bool",
--     "Data.Foldable", and re-exported by "Prelude".
--
-- [`Algebra.Lattice.BoundedLattice` (`Algebra.Lattice.BoundedMeetSemiLattice` and `Algebra.Lattice.BoundedJoinSemiLattice`)]:
--     `Algebra.Lattice.top` (greatest element also called maximum, or top
--     element), `Algebra.Lattice.bottom` (least element also called minimum,
--     or bottom element)
--
--     There is a relationship between `Algebra.Lattice.bottom` and
--     `Algebra.Lattice.top` values and the `Prelude.Bounded`'s
--     `Prelude.minBound` and `Prelude.maxBound`, see [the /Enum and Bounded/
--     section](#enum-and-bounded) for details.
--
-- [`Algebra.Heyting.Heyting` algebra]:
--     `Algebra.Heyting.neg` (logical negation), `Algebra.Heyting.==>` (logical
--     implication), `Algebra.Heyting.<=>` (logical equivalence, also known
--     \"if and only if\" and is often shortened as \"iff\")
--
--     Specialised version exists for the logical negation under the name `not`,
--     be aware that this conflicts with the operation from "Data.Bool" of the
--     same name. One that is also re-exported by "Prelude".
--
-- [others]:
--     `xor` (exclusive OR, exclusive disjunction, exclusive alternation,
--     logical non-equivalence, or logical inequality)
--
-- And they have following truth tables:
--
-- > -----------------------------------------
-- >   Meet operation / logical AND
-- > -----------|-----------------------------
-- >  x /\ y    | y
-- > -----------|---------|---------|---------
-- >  x         | False   | Unknown | True
-- > -----------|---------|---------|---------
-- >  False     | False   | False   | False
-- >  Unknown   | False   | Unknown | Unknown
-- >  True      | False   | Unknown | True
-- > -----------|---------|---------|---------
--
-- See documentation of @(`Algebra.Lattice./\`)@\/@(`&&`)@\/`and` for more
-- information.
--
-- > -----------------------------------------
-- >   Join operation / logical OR
-- > -----------|-----------------------------
-- >  x \/ y    | y
-- > -----------|---------|---------|---------
-- >  x         | False   | Unknown | True
-- > -----------|---------|---------|---------
-- >  False     | False   | Unknown | True
-- >  Unknown   | Unknown | Unknown | True
-- >  True      | True    | True    | True
-- > -----------|---------|---------|---------
--
-- See documentation of @(`Algebra.Lattice.\/`)@\/@(`||`)@\/`or` for more
-- information.
--
-- > ---------------------
-- >   Logical negation
-- > -----------|---------
-- >  x         | neg x
-- > -----------|---------
-- >  False     | True
-- >  Unknown   | Unknown
-- >  True      | False
-- > -----------|---------
--
-- See documentation of `Algebra.Heyting.neg`\/`not` for more information.
--
-- > -----------------------------------------
-- >            Logical implication
-- > -----------|-----------------------------
-- >  x ==> y   | y
-- > -----------|---------|---------|---------
-- >  x         | False   | Unknown | True
-- > -----------|---------|---------|---------
-- >  False     | True    | True    | True
-- >  Unknown   | Unknown | Unknown | True
-- >  True      | False   | Unknown | True
-- > -----------|---------|---------|---------
--
-- See documentation of @(`Algebra.Heyting.==>`)@ for more information.
--
-- > -----------------------------------------
-- >            Logical equivalence
-- > -----------|-----------------------------
-- >  x <=> y   | y
-- > -----------|---------|---------|---------
-- >  x         | False   | Unknown | True
-- > -----------|---------|---------|---------
-- >  False     | True    | Unknown | False
-- >  Unknown   | Unknown | Unknown | Unknown
-- >  True      | False   | Unknown | True
-- > -----------|---------|---------|---------
--
-- See documentation of @(`Algebra.Heyting.<=>`)@ for more information.
--
-- > -----------------------------------------
-- >               Exclusive OR
-- > -----------|-----------------------------
-- >  x `xor` y | y
-- > -----------|---------|---------|---------
-- >  x         | False   | Unknown | True
-- > -----------|---------|---------|---------
-- >  False     | False   | Unknown | True
-- >  Unknown   | Unknown | Unknown | Unknown
-- >  True      | True    | Unknown | False
-- > -----------|---------|---------|---------
--
-- See documentation of `xor` for more information.

-- | /O(1)/ Infix alias for logical AND operation `and`. Consider using
-- @("Algebra.Lattice".`Algebra.Lattice./\`)@ instead.
--
-- See documentation of `and` for
-- details.
--
-- === Notes:
--
-- *   This definition conflicts with the function of the same name exported by
--     "Data.Bool" and re-exported by "Prelude". See documentation in
--     /Importing/ section of "Data.Ternary#importing" module to understand how
--     to resolve this.
(&&) :: Ternary -> Ternary -> Ternary
(&&) = and
infixr 3 &&

-- | /O(1)/ Infix alias for logical OR operation `or`. Consider using
-- @("Algebra.Lattice".`Algebra.Lattice.\/`)@ instead.
--
-- See documentation of `or` for details.
--
-- === Notes:
--
-- *   This definition conflicts with the function of the same name exported by
--     "Data.Bool" and re-exported by "Prelude". See documentation in
--     /Importing/ section of "Data.Ternary#importing" module to understand how
--     to resolve this.
(||) :: Ternary -> Ternary -> Ternary
(||) = or
infixr 2 ||

-- ----------------------------------------------------------------------------

-- $overloaded-boolean
--
-- #overloaded-boolean#
--
-- While there isn't any overloaded boolean language extension, it is still
-- possible to use code that can work in multiple logical settings. This can be
-- achieved by leveraging `Algebra.Lattice.BoundedLattice`, which is a
-- combination of `Algebra.Lattice.BoundedMeetSemiLattice` and
-- `Algebra.Lattice.BoundedJoinSemiLattice`, giving us both
-- `Algebra.Lattice.bottom` and `Algebra.Lattice.top` values.
--
-- To be more specific, `Algebra.Lattice.bottom` and `Algebra.Lattice.top` can
-- be specialised to any `Algebra.Heyting.Heyting` algebra (also known as
-- pseudo-Boolean algebra) and get a sensible result:
--
-- @
-- `Algebra.Lattice.bottom` \@`Bool` = "Data.Bool".`Data.Bool.False`
-- `Algebra.Lattice.top` \@`Bool`    = "Data.Bool".`Data.Bool.True`
-- @
--
-- @
-- `Algebra.Lattice.bottom` \@`Ternary` = `False`
-- `Algebra.Lattice.top` \@`Ternary`    = `True`
-- @

-- ----------------------------------------------------------------------------

-- $basic-operations
--
-- #basic-operations#
--
-- Construction and evaluation of `Ternary` values.
--
-- Logical operation are in the [/Three-valued logical operations/ section
-- ](#logic-operations).

-- | /O(1)/ Case analysis for the `Ternary` type.
--
-- Expression @(`ternary` f u t p)@ evaluates into @f@ when @p@ is `False`, @u@
-- when @p@ is `Unknown`, and @t@ when @p@ is `True`.
--
-- === Properties:
--
-- Relationship between `ternary` and @"Data.Bool".`Data.Bool.bool`@:
--
-- @
-- `ternary` f u t = `unTernary` u ("Data.Bool".`Data.Bool.bool` f t)
-- @
--
-- @
-- `ternary` f u t = `Data.Maybe.maybe` u ("Data.Bool".`Data.Bool.bool` f t) `Data.Function..` `toMaybe`
-- @
--
-- === __Usage examples:__
--
-- >>> ternary "foo" "bar" "baz" True
-- "baz"
-- >>> ternary "foo" "bar" "baz" False
-- "foo"
-- >>> ternary "foo" "bar" "baz" Unknown
-- "bar"
--
-- Examples of how conversion functions can be reimplemented in terms of
-- `ternary` function:
--
-- @
-- `toBool` = `ternary` (`Data.Maybe.Just` "Data.Bool".`Bool.False`) `Nothing` (`Data.Maybe.Just` "Data.Bool".`Bool.True`)
-- `toInt` = `ternary` -1 0 1
-- `toEither` x = `ternary` (`Right` "Data.Bool".`Bool.False`) (`Left` x) (`Right` "Data.Bool".`Bool.True`)
-- `toFree` x = `ternary` `Heyting.Bottom` (`Heyting.Var` x) `Heyting.Top`
-- `toWide` x = `ternary` `Lattice.Wide.Bottom` (`Lattice.Wide.Middle` x) `Lattice.Wide.Top`
-- `toZeroHalfOne` = `ternary` `Zero` `Half` `One`
-- @
ternary
    :: a -- ^ Value used when `False`.
    -> a -- ^ Value used when `Unknown`.
    -> a -- ^ Value used when `True`.
    -> Ternary
    -> a
ternary f u t = \case
    False   -> f
    Unknown -> u
    True    -> t

-- | Evaluate `Ternary` value. This function is an equivalent of the
-- `Data.Maybe.maybe` function for `Ternary` type.
--
-- === Simplified definition:
--
-- @
-- unTernary x _ `Unknown`    = x
-- unTernary _ f (`IsBool` b) = f b
-- @
--
-- === __Special cases:__
--
-- @
-- `unTernary` = \\x f -> `Data.Maybe.maybe` x f `Data.Function..` `toMaybe`
-- @
--
-- @
-- `unTernary` `Data.Maybe.Nothing` `Data.Maybe.Just` = `toMaybe`
-- @
--
-- === __Usage examples:__
--
-- >>> unTernary "Unknown" show False
-- "False"
-- >>> unTernary "Unknown" show Unknown
-- "Unknown"
unTernary :: r -> (Bool -> r) -> Ternary -> r
unTernary = \x f -> \case
    Unknown  -> x
    IsBool b -> f b

-- | /O(1)/ Smart constructor that allows us to convert standard `Bool`ean
-- (two-value logic) to `Ternary`. The result will never be the value
-- `Unknown`.
--
-- Consider using `MkTernary` pattern synonym (data constructor), for converting
-- values of type @(`Maybe` `Bool`)@, or `IsBool` pattern synonym is more
-- approprate for your purposes instead of using this function.
--
-- === Truth table:
--
-- > -----------|-----------------------
-- >  x :: Bool | fromBool x :: Ternary
-- > -----------|-----------------------
-- >  False     | False
-- >  True      | True
-- >  N/A       | Unknown
-- > -----------|-----------------------
--
-- === Properties:
--
-- @
-- `fromBool` = `IsBool`
-- @
--
-- @
-- ∀x. `toMaybe` . `fromBool` = `Data.Maybe.Just`
-- @
--
-- @
-- ∀x. `toBool` x `Data.Function..` `fromBool` = `id`
-- @
--
-- === __Special cases:__
--
-- @
-- `fromBool` = `MkTernary` `Data.Function..` `Data.Maybe.Just`
-- @
fromBool :: Bool -> Ternary
fromBool = IsBool

-- | /O(1)/ Convert `Ternary` value to `Bool` (two-value logic) by mapping
-- `Unknown` to specified value.
--
-- === Truth table:
--
-- > ------------|-----------------------------
-- >  toBool x y | y
-- > ------------|---------|---------|---------
-- >  x          | False   | Unknown | True
-- > ------------|---------|---------|---------
-- >  False      | False   | False   | True
-- >  True       | False   | True    | True
-- > ------------|---------|---------|---------
--
-- === Simplified definition:
--
-- The actual definition is equivalent to the following:
--
-- @
-- `toBool` x `Unknown`    = x
-- `toBool` _ (`IsBool` b) = b
-- @
--
-- === Properties:
--
-- @
-- ∀x. `toBool` x `Data.Function..` `fromBool` = `id`
-- @
--
-- === __Special cases:__
--
-- @
-- toBool x = "Data.Maybe".`Data.Maybe.fromMaybe` x . `toMaybe`
-- @
toBool :: Bool -> Ternary -> Bool
toBool x = \case
    IsBool b -> b
    Unknown  -> x

-- | /O(1)/ Smart constructor that allows creation of `Ternary` value from
-- common @(`Maybe` `Bool`)@ value.
--
-- Consider if using `MkTernary` data constructor, for converting values of
-- type @(`Maybe` `Bool`)@ or `IsBool`, pattern synonym is more approprate for
-- your purposes instead of using this function.
--
-- === Truth table:
--
-- > ------------|-------------
-- >  x          | fromMaybe x
-- > ------------|-------------
-- >  Just False | False
-- >  Nothing    | Unknown
-- >  Just True  | True
-- > ------------|-------------
--
-- === Properties:
--
-- @
-- fromMaybe = `MkTernary`
-- @
--
-- @
-- `fromMaybe` `Data.Function..` `toMaybe` = `id`
-- `toMaybe` `Data.Function..` `fromMaybe` = `id`
-- @
--
-- @
-- `MkTernary` `Data.Function..` `fromMaybe` = `id`
-- @
--
-- === __Special cases:__
--
-- @
-- fromMaybe = "Data.Maybe".`Data.Maybe.maybe` `Unknown` `fromBool`
-- @
--
-- @
-- fromMaybe = "Data.Maybe".`Data.Maybe.maybe` `Unknown` `IsBool`
-- @
--
-- === Notes:
--
-- *   This definition conflicts with the function of the same name exported by
--     "Data.Maybe". See documentation in /Importing/ section of
--     "Data.Ternary#importing" module to understand how to resolve this.
fromMaybe :: Maybe Bool -> Ternary
fromMaybe = MkTernary

-- | /O(1)/ Check if the `Ternary` value is either `True` or `False`.
--
-- === Truth table:
--
-- > --------------|-------------------
-- >  x :: Ternary | isKnown x :: Bool
-- > --------------|-------------------
-- >  False        | True
-- >  Unknown      | False
-- >  True         | True
-- > --------------|-------------------
--
-- === Properties:
--
-- @
-- isKnown = "Data.Bool".`Data.Bool.not` . `isUnknown`
-- @
--
-- === __Special cases:__
--
-- @
-- isKnown = `ternary` "Data.Bool".`Bool.True` "Data.Bool".`Bool.False` "Data.Bool".`Bool.True`
-- @
--
-- @
-- isKnown = "Data.Maybe".`Data.Maybe.maybe` "Data.Bool".`Bool.False` (`Data.Function.const` "Data.Bool".`Bool.True`) `Data.Function..` `toMaybe`
-- @
--
-- === __Usage examples:__
--
-- >>> isKnown True
-- True
-- >>> isKnown Unknown
-- False
-- >>> isKnown False
-- True
isKnown :: Ternary -> Bool
isKnown = \case
    Unknown  -> Bool.False
    IsBool{} -> Bool.True

-- | /O(1)/ Check if the `Ternary` value is `Unknown`.
--
-- === Truth table:
--
-- > --------------|-------------------
-- >  x :: Ternary | isKnown x :: Bool
-- > --------------|-------------------
-- >  False        | False
-- >  Unknown      | True
-- >  True         | False
-- > --------------|-------------------
--
-- === Properties:
--
-- @
-- isUnknown = "Data.Bool".`Data.Bool.not` . `isKnown`
-- @
--
-- === __Special cases:__
--
-- @
-- isUnknown = `ternary` "Data.Bool".`Bool.False` "Data.Bool".`Bool.True` "Data.Bool".`Bool.False`
-- @
--
-- @
-- isUnknown = "Data.Maybe".`Data.Maybe.maybe` "Data.Bool".`Bool.True` (`Data.Function.const` "Data.Bool".`Bool.False`) `Data.Function..` `toMaybe`
-- @
--
-- === __Usage examples:__
--
-- >>> isUnknown True
-- False
-- >>> isUnknown Unknown
-- True
-- >>> isUnknown False
-- False
isUnknown :: Ternary -> Bool
isUnknown = \case
    Unknown  -> Bool.True
    IsBool{} -> Bool.False

-- ----------------------------------------------------------------------------

-- $foldable
--
-- #foldable#
--
-- Specialised folds for `Ternary` values.
--
-- Standard functions from "Data.Foldable" that use `Ternary` instead of `Bool`
-- can be found in "Data.Ternary.Foldable" module as they are intentionally not
-- exported from this module due to them clashing with the definitions from
-- "Data.Foldable".

-- | /O(n)/ Returns the first value that is not `Unknown`. If there's no such
-- value present or the list is empty then `Unknown` is returned.
--
-- === Properties:
--
-- @
-- `firstKnown` [] = `Unknown`
-- @
--
-- Applying to single value doesn't change the input:
--
-- @
-- ∀x. `firstKnown` [x] = x
-- @
--
-- === __Usage examples:__
--
-- >>> firstKnown []
-- Unknown
-- >>> firstKnown [Unknown, Unknown, Unknown]
-- Unknown
-- >>> firstKnown [Unknown, False, Unknown, True]
-- False
firstKnown :: Foldable t => t Ternary -> Ternary
firstKnown = Monoid.fromFirst #. foldMap Monoid.toFirst

-- | /O(n)/ Returns the first value that is not `Unknown`. If there's no such
-- value present then `Unknown` is returned.
--
-- === Properties:
--
-- Applying to single value doesn't change the input:
--
-- @
-- `firstKnown1` `Data.Function..` "Data.List.NonEmpty".`Data.List.NonEmpty.singleton` = `id`
-- @
--
-- === __Usage examples:__
--
-- >>> import Data.List.NonEmpty (NonEmpty((:|)))
-- >>> firstKnown1 (Unknown :| [Unknown, Unknown])
-- Unknown
-- >>> firstKnown1 (Unknown :| [False, Unknown, True])
-- False
firstKnown1 :: Foldable1 t => t Ternary -> Ternary
firstKnown1 = Monoid.fromFirst #. foldMap1 Monoid.toFirst

-- | /O(n)/ Returns the last value that is not `Unknown`. If there's no such
-- value present or the list is empty then `Unknown` is returned.
--
-- === Properties:
--
-- @
-- `lastKnown` [] = `Unknown`
-- @
--
-- Applying to single value doesn't change the input:
--
-- @
-- ∀x. `lastKnown` [x] = x
-- @
--
-- === __Usage examples:__
--
-- >>> lastKnown []
-- Unknown
-- >>> lastKnown [Unknown, Unknown, Unknown]
-- Unknown
-- >>> lastKnown [Unknown, False, Unknown, True]
-- True
lastKnown :: Foldable t => t Ternary -> Ternary
lastKnown = Monoid.fromLast #. foldMap Monoid.toLast

-- | /O(n)/ Returns the last value that is not `Unknown`. If there's no such
-- value present then `Unknown` is returned.
--
-- === Properties:
--
-- Applying to single value doesn't change the input:
--
-- @
-- `lastKnown1` `Data.Function..` "Data.List.NonEmpty".`Data.List.NonEmpty.singleton` = `id`
-- @
--
-- === __Usage examples:__
--
-- >>> import Data.List.NonEmpty (NonEmpty((:|)))
-- >>> lastKnown1 (Unknown :| [Unknown, Unknown])
-- Unknown
-- >>> lastKnown1 (Unknown :| [False, Unknown, True])
-- False
lastKnown1 :: Foldable1 t => t Ternary -> Ternary
lastKnown1 = Monoid.fromLast #. foldMap1 Monoid.toLast

-- ----------------------------------------------------------------------------

-- $monoids
--
-- #monoids#
--
-- Module "Data.Ternary.Monoid" provides `Ternary` alternatives to
-- `Data.Monoid.Monoid`s that otherwise use `Bool`. These definitions are
-- intentionally not exported from this module due to them clashing with the
-- definitions from "Data.Monoid". See "Data.Ternary.Monoid" module for more
-- information.

-- ----------------------------------------------------------------------------

-- $interoperability
--
-- #interoperability#
--
-- Alternatives to common `Bool`ean functions that use `Ternary` instead.
--
-- See also the [/Conversion/ section](#conversion) that deals with conversion
-- between various representations of three-value and two-value logic.

-- | `Eq`'s equality @(`==`)@ operation lifted to `Ternary` logic.
--
-- === Truth table:
--
-- > --------|----------|--------|-----------
-- >  x == y | x `eq` y | x /= y | x `neq` y
-- > --------|----------|--------|-----------
-- >  False  | False    | True   | True
-- >  True   | True     | False  | False
-- > --------|----------|--------|-----------
--
-- === Simplified definition:
--
-- @
-- x \``eq`\` y = `IsBool` (x == y)
-- @
--
-- === __Special cases:__
--
-- @
-- `eq` = `liftBool2` (`==`)
-- @
--
-- === Notes:
--
-- *   Complexity is the same as the complexity of the @(`==`)@ method of a
--     specific `Eq` instance.
eq :: Eq a => a -> a -> Ternary
eq = \x y -> IsBool (x == y)

-- | `Eq`'s inequality @(`/=`)@ operation lifted to `Ternary` logic.
--
-- See documentation of the `eq` function for more information including
-- /Truth table/.
--
-- === __Special cases:__
--
-- @
-- `neq` = `liftBool2` (`/=`)
-- @
--
-- === Notes:
--
-- *   Complexity is the same as the complexity of the @(`/=`)@ method of a
--     specific `Eq` instance.
neq :: Eq a => a -> a -> Ternary
neq = \x y -> IsBool (x /= y)

infix 4 `eq`, `neq`

-- | `Ord`'s less-than @(`<`)@ operation lifted to `Ternary` logic.
--
-- === Truth table:
--
-- > --------|----------
-- >  x < y  | x `lt` y
-- > --------|----------
-- >  False  | False
-- >  True   | True
-- > --------|----------
--
-- === __Special cases:__
--
-- @
-- `lt` = `liftBool2` (`<`)
-- @
--
-- === Notes:
--
-- *   Complexity is the same as the complexity of the @(`<`)@ method of a
--     specific `Ord` instance.
lt :: Ord a => a -> a -> Ternary
lt = \x y -> IsBool (x < y)

-- | `Ord`'s less-than-or-equal @(`<=`)@ operation lifted to `Ternary` logic.
--
-- === Truth table:
--
-- > --------|----------
-- >  x <= y | x `le` y
-- > --------|----------
-- >  False  | False
-- >  True   | True
-- > --------|----------
--
-- === __Special cases:__
--
-- @
-- `le` = `liftBool2` (`<=`)
-- @
--
-- === Notes:
--
-- *   Complexity is the same as the complexity of the @(`<=`)@ method of a
--     specific `Ord` instance.
le :: Ord a => a -> a -> Ternary
le = \x y -> IsBool (x <= y)

-- | `Ord`'s greater-than @(`<`)@ operation lifted to `Ternary` logic.
--
-- === Truth table:
--
-- > -------|----------
-- >  x > y | x `gt` y
-- > -------|----------
-- >  False | False
-- >  True  | True
-- > -------|----------
--
-- === __Special cases:__
--
-- @
-- `gt` = `liftBool2` (`>`)
-- @
--
-- === Notes:
--
-- *   Complexity is the same as the complexity of the @(`>`)@ method of a
--     specific `Ord` instance.
gt :: Ord a => a -> a -> Ternary
gt = \x y -> IsBool (x > y)

-- | `Ord`'s greater-than-or-equal @(`>=`)@ operation lifted to `Ternary`
-- logic.
--
-- === Truth table:
--
-- > --------|----------
-- >  x >= y | x `ge` y
-- > --------|----------
-- >  False  | False
-- >  True   | True
-- > --------|----------
--
-- === __Special cases:__
--
-- @
-- `ge` = `liftBool2` (`>=`)
-- @
--
-- === Notes:
--
-- *   Complexity is the same as the complexity of the @(`>=`)@ method of a
--     specific `Ord` instance.
ge :: Ord a => a -> a -> Ternary
ge = \x y -> IsBool (x >= y)

infix 4 `lt`, `le`, `gt`, `ge`

-- | /O(1)/ Function returns `True` iff its argument is `Nothing`.
--
-- === Truth table:
--
-- > ---------|-------------
-- >  x       | isNothing x
-- > ---------|-------------
-- >  Nothing | True
-- >  Just _  | False
-- > ---------|-------------
--
-- === Simplified definition:
--
-- The actual definition is equivalent to the following:
--
-- @
-- `isNothing` `Nothing` = `True`
-- `isNothing` _       = `False`
-- @
--
-- === Properties:
--
-- @
-- isNothing = `Algebra.Heyting.neg` `Data.Function..` `isJust`
-- @
--
-- === __Special cases:__
--
-- @
-- isNothing = `liftBool` "Data.Maybe".`Data.Maybe.isNothing`
-- @
--
-- @
-- isNothing = `fromBool` `Data.Function..` "Data.Maybe".`Data.Maybe.isNothing`
-- @
--
-- @
-- isNothing = `IsBool` `Data.Function..` "Data.Maybe".`Data.Maybe.isNothing`
-- @
--
-- === Notes:
--
-- *   This definition conflicts with the function of the same name exported by
--     "Data.Maybe". See documentation in /Importing/ section of
--     "Data.Ternary#importing" module to understand how to resolve this.
--
-- === __Usage examples:__
--
-- >>> isNothing (Nothing @())
-- True
-- >>> isNothing (Just ())
-- False
isNothing :: Maybe a -> Ternary
isNothing = \case
    Nothing -> True
    _       -> False

-- | /O(1)/ Function returns `True` iff its argument is `Data.Maybe.Just`.
--
-- === Truth table:
--
-- > ---------|----------
-- >  x       | isJust x
-- > ---------|----------
-- >  Nothing | False
-- >  Just _  | True
-- > ---------|----------
--
-- === Simplified definition:
--
-- The actual definition is equivalent to the following:
--
-- @
-- `isJust` `Data.Maybe.Just`{} = `True`
-- `isJust` _      = `False`
-- @
--
-- === Properties:
--
-- @
-- `isJust` = `Algebra.Heyting.neg` `Data.Function..` `isNothing`
-- @
--
-- === __Special cases:__
--
-- @
-- isJust = `liftBool` "Data.Maybe".`Data.Maybe.isJust`
-- @
--
-- @
-- isJust = `fromBool` `Data.Function..` "Data.Maybe".`Data.Maybe.isJust`
-- @
--
-- @
-- isJust = `IsBool` `Data.Function..` "Data.Maybe".`Data.Maybe.isJust`
-- @
--
-- === Notes:
--
-- *   This definition conflicts with the function of the same name exported by
--     "Data.Maybe". See documentation in /Importing/ section of
--     "Data.Ternary#importing" module to understand how to resolve this.
--
-- === __Usage examples:__
--
-- >>> isJust (Nothing @())
-- False
-- >>> isJust (Just ())
-- True
isJust :: Maybe a -> Ternary
isJust = \case
    Nothing -> False
    _       -> True

-- | /O(1)/ Function returns `True` iff its argument is `Right`.
--
-- === Truth table:
--
-- > ---------|----------
-- >  x       | isLeft x
-- > ---------|----------
-- >  Left _  | False
-- >  Right _ | True
-- > ---------|----------
--
-- === Properties:
--
-- @
-- isRight = `Algebra.Heyting.neg` `Data.Function..` `isLeft`
-- @
--
-- === Notes:
--
-- *   This definition conflicts with the function of the same name exported by
--     "Data.Either". See documentation in /Importing/ section of
--     "Data.Ternary#importing" module to understand how to resolve this.
--
-- === __Usage examples:__
--
-- >>> isRight (Left ())
-- False
-- >>> isRight (Right ())
-- True
isRight :: Either a b -> Ternary
isRight = \case
    Right{} -> True
    _       -> False

-- | /O(1)/ Function returns `True` iff its argument is `Left`.
--
-- === Truth table:
--
-- > ---------|----------
-- >  x       | isLeft x
-- > ---------|----------
-- >  Left _  | True
-- >  Right _ | False
-- > ---------|----------
--
-- === Properties:
--
-- @
-- isLeft = `Algebra.Heyting.neg` `Data.Function..` `isRight`
-- @
--
-- === Notes:
--
-- *   This definition conflicts with the function of the same name exported by
--     "Data.Either". See documentation in /Importing/ section of
--     "Data.Ternary#importing" module to understand how to resolve this.
--
-- === __Usage examples:__
--
-- >>> isLeft (Left ())
-- True
-- >>> isLeft (Right ())
-- False
isLeft :: Either a b -> Ternary
isLeft = \case
    Left{} -> True
    _      -> False

-- | Conditionally execute an expression when the first argument is `False`.
-- This is a `Ternary` variant of monadic `Control.Monad.unless` and it follows
-- the same rule:
--
-- === Value table:
--
-- > ---------|------------
-- >  x       | unless x f
-- > ---------|------------
-- >  False   | f
-- >  Unknown | pure ()
-- >  True    | pure ()
-- > ---------|------------
--
-- === Simplified definition:
--
-- The actual definition is equivalent to the following:
--
-- @
-- `unless` `False` x = x
-- `unless` _     _ = `pure` ()
-- @
--
-- === Properties:
--
-- @
-- `unless` = `when` . `Algebra.Heyting.neg`
-- @
--
-- === Notes:
--
-- *   This definition conflicts with the function of the same name exported by
--     "Control.Monad". See documentation in /Importing/ section of
--     "Data.Ternary#importing" module to understand how to resolve this.
--
-- === __Usage examples__
--
-- @
-- {-…-} do
--     exists <- checkIfExists {-…-}
--     `unless` exists do
--        -- Performed only when exists = `False`
--        {-…-}
--     {-…-}
-- @
unless :: Applicative f => Ternary -> f () -> f ()
unless = \case
    False -> id
    _     -> \_ -> pure ()

-- | Conditionally execute an expression when the first argument is `True`.
-- This is a `Ternary` variant of monadic `Control.Monad.when`.
--
-- === Value table:
--
-- > ---------|----------
-- >  x       | when x f
-- > ---------|----------
-- >  False   | pure ()
-- >  Unknown | pure ()
-- >  True    | f
-- > ---------|----------
--
-- === Simplified definition:
--
-- The actual definition is equivalent to the following:
--
-- @
-- `when` `True` f = f
-- `when` _    _ = `pure` ()
-- @
--
-- === Properties:
--
-- @
-- `when` = `unless` . `Algebra.Heyting.neg`
-- @
--
-- === Notes:
--
-- *   This definition conflicts with the function of the same name exported by
--     "Control.Monad". See documentation in /Importing/ section of
--     "Data.Ternary#importing" module to understand how to resolve this.
--
-- === __Usage examples__
--
-- @
-- {-…-} do
--     exists <- checkIfExists {-…-}
--     `when` exists do
--        -- Performed only when exists = `True`
--        {-…-}
--     {-…-}
-- @
when :: Applicative f => Ternary -> f () -> f ()
when = \case
    True -> id
    _    -> \_ -> pure ()

-- | Similar to monadic `Control.Monad.when` and `Control.Monad.unless` that
-- checks if the value is `Unknown`.
--
-- === Value table:
--
-- > ---------|----------------
-- >  x       | unknowable x f
-- > ---------|----------------
-- >  False   | pure ()
-- >  Unknown | f
-- >  True    | pure ()
-- > ---------|----------------
--
-- === Simplified definition:
--
-- The actual definition is equivalent to the following:
--
-- @
-- `unknowable` `Unknown` x = x
-- `unknowable` _       _ = `pure` ()
-- @
--
-- === __Usage examples__
--
-- @
-- {-…-} do
--     isValid <- validate {-…-}
--     `unknowable` isValid do
--        -- Performed only when isValid = `Unknown`
--        {-…-}
--     {-…-}
-- @
unknowable :: Applicative f => Ternary -> f () -> f ()
unknowable = \case
    Unknown  -> id
    IsBool{} -> \_ -> pure ()

-- | Similar to monadic `Control.Monad.when` and `Control.Monad.unless` that
-- checks if the value is either `True` or `False`.
--
-- === Value table:
--
-- > ---------|-----------
-- >  x       | known x f
-- > ---------|-----------
-- >  False   | f False
-- >  Unknown | pure ()
-- >  True    | f True
-- > ---------|-----------
--
-- === Simplified definition:
--
-- The actual definition is equivalent to the following:
--
-- @
-- `known` `Unknown`    _ = pure ()
-- `known` (`IsBool` b) f = f b
-- @
--
-- === __Usage examples__
--
-- @
-- {-…-} do
--     isValid <- validate {-…-}
--     `known` isValid \r -> do
--        -- Performed only when isValid = `True` or `False`
--        {-…-}
--     {-…-}
-- @
known :: Applicative f => Ternary -> (Bool -> f ()) -> f ()
known = \case
    Unknown  -> \_ -> pure ()
    IsBool b -> \f -> f b

-- | Fail a computation when the first argument is not `True`.
--
-- === Value table:
--
-- > ---------|---------
-- >  x       | guard x
-- > ---------|---------
-- >  False   | empty
-- >  Unknown | empty
-- >  True    | pure ()
-- > ---------|---------
--
-- === Simplified definition:
--
-- The actual definition is equivalent to the following:
--
-- @
-- `guard` `True` = `pure` ()
-- `guard` _    = `empty` -- Note that this is used for `False` and `Unknown`
-- @
--
-- === Notes:
--
-- *   This definition conflicts with the function of the same name exported by
--     "Control.Monad". See documentation in /Importing/ section of
--     "Data.Ternary#importing" module to understand how to resolve this.
--
-- === __Usage examples__
--
-- >>> guard @Maybe False
-- Nothing
-- >>> guard @Maybe Unknown
-- Nothing
-- >>> guard @Maybe True
-- Just ()
guard :: Alternative f => Ternary -> f ()
guard = \case
    True -> pure ()
    _    -> empty

-- ----------------------------------------------------------------------------

-- $conversion
--
-- #conversion#
--
-- There are various other representations of /three-value logic/. The
-- following table lists some of them:
--
-- > ---------|------------|----------|-----|-------------|--------|----------
-- >  Ternary | Maybe Bool | Ordering | Int | ZeroHalfOne | Free   | Wide
-- > ---------|------------|----------|-----|-------------|--------|----------
-- >  False   | Just False | LT       | -1  | Zero        | Bottom | Bottom
-- >  Unknown | Nothing    | EQ       |  0  | Half        | Var x  | Middle x
-- >  True    | Just True  | GT       | +1  | One         | Top    | Top
-- > ---------|------------|----------|-----|-------------|--------|----------
--
-- See also [the /Data format encoding/ section](#data-encoding) for practical
-- examples of the above can be used.

-- | Lift a function returning a `Bool` to a function that returns `Ternary`.
--
-- === __Usage examples:__
--
-- @
-- liftBool "Data.Bool".`Data.Bool.not` :: `Bool` -> `Ternary`
-- @
liftBool :: (a -> Bool) -> a -> Ternary
liftBool f = \x -> IsBool (f x)

-- | Lift a function returning a `Bool` to a function that returns `Ternary`.
--
-- === __Usage examples:__
--
-- @
-- liftBool2 (`Data.Bool.&&`) :: `Bool` -> `Bool` -> `Ternary`
-- @
liftBool2 :: (a -> b -> Bool) -> a -> b -> Ternary
liftBool2 f = \x y -> IsBool (f x y)

-- ----------------------------------------------------------------------------

-- $ordering-conversion
--
-- Mapping between `Ternary` and `Ordering` is as follows:
--
-- > ---------|----------
-- >  Ternary | Ordering
-- > ---------|----------
-- >  False   | LT
-- >  Unknown | EQ
-- >  True    | GT
-- > ---------|----------
--
-- Converting to `Ordering` is also possible using the following:
--
-- @
-- (\``compare`\` `Unknown`) :: `Ternary` -> `Ordering`
-- @
--
-- Mapping between Ordering and other representations is as follows:
--
-- > ----------|-----|-------------
-- >  Ordering | Int | ZeroHalfOne
-- > ----------|-----|-------------
-- >  LT       | -1  | Zero
-- >  EQ       |  0  | Half
-- >  GT       | +1  | One
-- > ----------|-----|-------------
--
-- Some conversion functions can be implemented as follows:
--
-- @
-- (\``compare`\` 0) :: `Int` -> `Ordering`
-- (\``compare`\` `Half`) :: `ZeroHalfOne` -> `Ordering`
-- @

-- ----------------------------------------------------------------------------

-- $conversion-between-representations
--
-- #conversion-between-representations#

-- | Fail a computation when the first argument is `Unknown`.
--
-- === Truth table:
--
-- > --------------|------------
-- >  x :: Ternary | alt x
-- > --------------|------------
-- >  False        | pure False
-- >  Unknown      | empty
-- >  True         | pure True
-- > --------------|------------
--
-- === Simplified definition:
--
-- The actual definition is equivalent to the following:
--
-- @
-- `alt` `Unknown`    = `empty`
-- `alt` (`IsBool` b) = `pure` b
-- @
--
-- === __Special cases:__
--
-- Function `toMaybe` is just a special case of `alt` restricted to `Maybe`:
--
-- @
-- `toMaybe` = alt :: `Ternary` -> `Maybe` `Bool`
-- @
--
-- @
-- alt = `unTernary` `empty` `pure`
-- @
alt :: Alternative f => Ternary -> f Bool
alt = \case
    Unknown  -> empty
    IsBool b -> pure b
{-# SPECIALISE alt :: Alternative f => Ternary -> Monoid.Alt f Bool #-}
{-# SPECIALISE alt :: Alternative f => Ternary -> Monoid.Ap  f Bool #-}
{-# SPECIALISE alt ::                  Ternary -> Maybe Bool        #-}
{-# SPECIALISE alt ::                  Ternary -> List Bool         #-}

-- | /O(1)/ Convert `Ternary` value to `Heyting.Free` Heyting algebra. The
-- `Unknown` value is interpreted as a variable (`Heyting.Var`).
--
-- === Value table:
--
-- > --------------|------------
-- >  y :: Ternary | isFree x y
-- > --------------|------------
-- >  False        | Bottom
-- >  Unknown      | Var x
-- >  True         | Top
-- > --------------|------------
--
-- === Properties:
--
-- @
-- ∀x. `toFree` x `Algebra.Lattice.top`    = `Algebra.Lattice.top`
-- ∀x. `toFree` x `Algebra.Lattice.bottom` = `Algebra.Lattice.bottom`
-- @
--
-- === __Usage examples:__
--
-- >>> toFree "foo" False
-- Heyting.Bottom
-- >>> toFree "foo" Unknown
-- Heyting.Var "foo"
-- >>> toFree "foo" True
-- Heyting.Top
toFree :: a -> Ternary -> Heyting.Free a
toFree x = \case
    False   -> Heyting.Bottom
    Unknown -> Heyting.Var x
    True    -> Heyting.Top

-- | /O(1)/ Convert `Ternary` value to `Lattice.Wide` lattice.
--
-- === Value table:
--
-- > --------------|------------
-- >  y :: Ternary | toWide x y
-- > --------------|------------
-- >  False        | Bottom
-- >  Unknown      | Middle x
-- >  True         | Top
-- > --------------|------------
--
-- === Properties:
--
-- @
-- ∀x. `toWide` x `Algebra.Lattice.top`    = `Algebra.Lattice.top`
-- ∀x. `toWide` x `Algebra.Lattice.bottom` = `Algebra.Lattice.bottom`
-- @
--
-- === __Usage examples:__
--
-- >>> toWide () False
-- Lattice.Wide.Bottom
-- >>> toWide () Unknown
-- Lattice.Wide.Middle ()
-- >>> toWide () True
-- Lattice.Wide.Top
toWide :: a -> Ternary -> Lattice.Wide a
toWide x = \case
    False   -> Lattice.Wide.Bottom
    Unknown -> Lattice.Wide.Middle x
    True    -> Lattice.Wide.Top

-- | /O(1)/ Convert `Ternary` value to `Lattice.Levitated` lattice.
--
-- === Value table:
--
-- > --------------|-----------------
-- >  y :: Ternary | toLevitated x y
-- > --------------|-----------------
-- >  False        | Bottom
-- >  Unknown      | Leviate x
-- >  True         | Top
-- > --------------|-----------------
--
-- === Properties:
--
-- @
-- ∀x. `toLevitated` x `Algebra.Lattice.top`    = `Algebra.Lattice.top`
-- ∀x. `toLevitated` x `Algebra.Lattice.bottom` = `Algebra.Lattice.bottom`
-- @
--
-- === __Usage examples:__
--
-- >>> toLevitated () False
-- Lattice.Levitated.Bottom
-- >>> toLevitated () Unknown
-- Lattice.Levitated.Levitate ()
-- >>> toLevitated () True
-- Lattice.Levitated.Top
toLevitated :: a -> Ternary -> Lattice.Levitated a
toLevitated x = \case
    False   -> Lattice.Levitated.Bottom
    Unknown -> Lattice.Levitated.Levitate x
    True    -> Lattice.Levitated.Top

-- | /O(1)/ Convert `Ternary` value to @(`Either` a `Bool`)@.
--
-- `Either` is commonly used for error reporting, in such setting this function
-- can turn `Unknown` into an error.
--
-- @
-- data Error = SomethingUnrecognised {-…-}
-- data Result = {-…-}
--
-- {-…-} :: `Either` Error Result
-- {-…-} = do
--     {-…-}
--     `toEither` SomethingUnrecognised checkSomething
--     {-…-}
-- @
--
-- === Value table:
--
-- > --------------|--------------
-- >  y :: Ternary | toEither x y
-- > --------------|--------------
-- >  False        | Right False
-- >  Unknown      | Left x
-- >  True         | Right True
-- > --------------|--------------
--
-- === Properties:
--
-- @
-- ∀x. `toEither` x `Data.Function..` `fromBool` = `Right`
-- @
--
-- === __Usage examples:__
--
-- >>> toEither () False
-- Right False
-- >>> toEither () Unknown
-- Left ()
--
-- >>> :set -XImportQualifiedPost
-- >>> import Data.Bool qualified as Bool
-- >>> toEither () (IsBool Bool.True)
-- Right True
toEither :: a -> Ternary -> Either a Bool
toEither x = \case
    Unknown  -> Left x
    IsBool b -> Right b

-- | /O(1)/ Convert `Ternary` value into `ZeroHalfOne` value using the
-- following mapping:
--
-- === Truth table:
--
-- > --------------|-----------------
-- >  x :: Ternary | toZeroHalfOne x
-- > --------------|-----------------
-- >  False        | Zero
-- >  Unknown      | Half
-- >  True         | One
-- > --------------|-----------------
--
-- === __Usage examples:__
--
-- >>> toZeroHalfOne False
-- Zero
-- >>> toZeroHalfOne Unknown
-- Half
-- >>> toZeroHalfOne True
-- One
toZeroHalfOne :: Ternary -> ZeroHalfOne
toZeroHalfOne = \case
    False   -> Zero
    Unknown -> Half
    True    -> One

-- | /O(1)/ Convert `ZeroHalfOne` value into `Ternary` value. This is an
-- inverse of `toZeroHalfOne`.
--
-- === Truth table:
--
-- > ------------------|------------------------------
-- >  x :: ZeroHalfOne | fromZeroHalfOne x :: Ternary
-- > ------------------|------------------------------
-- >  Zero             | False
-- >  Half             | Unknown
-- >  One              | True
-- > ------------------|------------------------------
--
-- === __Usage examples:__
--
-- >>> toZeroHalfOne Zero
-- False
-- >>> toZeroHalfOne Half
-- Unknown
-- >>> toZeroHalfOne One
-- True
fromZeroHalfOne :: ZeroHalfOne -> Ternary
fromZeroHalfOne = \case
    Zero -> False
    Half -> Unknown
    One  -> True

-- | /O(1)/ Generalised `toInt`, see its documentation for more information.
--
-- === Truth table:
--
-- > --------------|--------------
-- >  x :: Ternary | toIntegral x
-- > --------------|--------------
-- >  False        | -1
-- >  Unknown      |  0
-- >  True         | +1
-- > --------------|--------------
--
-- === WARNING:
--
-- This function doesn't work correctly for unsigned integers.
--
-- >>> toIntegral False :: Word8
-- 255
-- >>> -1 :: Word8
-- 255
toIntegral :: Integral a => Ternary -> a
toIntegral = \case
    False   -> -1
    Unknown ->  0
    True    ->  1
{-# SPECIALISE toIntegral :: Ternary -> Int     #-}
{-# SPECIALISE toIntegral :: Ternary -> Int8    #-}
{-# SPECIALISE toIntegral :: Ternary -> Int16   #-}
{-# SPECIALISE toIntegral :: Ternary -> Int32   #-}
{-# SPECIALISE toIntegral :: Ternary -> Int64   #-}
{-# SPECIALISE toIntegral :: Ternary -> Integer #-}

-- | Generalised `fromInt`, see its documentation for more information.
--
-- === Truth table:
--
-- > ----------|----------------
-- >  x        | fromIntegral x
-- > ----------|----------------
-- >  (-∞, -1] | False
-- >  0        | Unknown
-- >  [1, ∞)   | True
-- > ----------|----------------
--
-- === WARNING:
--
-- Unsigned integers cannot represent the `False` value.
--
-- >>> fromIntegral (0 :: Word8)
-- Unknown
-- >>> fromIntegral (1 :: Word8)
-- True
-- >>> -1 :: Word8
-- 255
-- >>> fromIntegral (-1 :: Word8)
-- True
--
-- === Notes:
--
-- *   This definition conflicts with the function of the same name exported by
--     "Prelude". See documentation in /Importing/ section of
--     "Data.Ternary#importing" module to understand how to resolve this.
fromIntegral :: Integral a => a -> Ternary
fromIntegral n = case compare (toInteger n) 0 of
    LT -> False
    EQ -> Unknown
    GT -> True
{-# SPECIALISE fromIntegral :: Int     -> Ternary #-}
{-# SPECIALISE fromIntegral :: Int8    -> Ternary #-}
{-# SPECIALISE fromIntegral :: Int16   -> Ternary #-}
{-# SPECIALISE fromIntegral :: Int32   -> Ternary #-}
{-# SPECIALISE fromIntegral :: Int64   -> Ternary #-}
{-# SPECIALISE fromIntegral :: Integer -> Ternary #-}

-- ----------------------------------------------------------------------------

-- $data-encoding
--
-- #data-encoding#

-- ----------------------------------------------------------------------------

-- $json-encoding
--
-- #json-encoding#
--
-- Instances for `Data.Aeson.FromJSON` and `Data.Aeson.ToJSON` type classes are
-- provided. Values of `Ternary` are encoded in the same way as
-- @`Maybe` `Bool`@ values. To be more specific, the following table represents
-- how `Ternary` values are encoded:
--
-- > ---------|-------
-- >  Haskell | JSON
-- > ---------|-------
-- >  False   | false
-- >  Unknown | null
-- >  True    | true
-- > ---------|-------
--
-- For more information see "Data.Aeson" module of [@aeson@ package
-- ](https://hackage.haskell.org/package/aeson).

-- ----------------------------------------------------------------------------

-- $dhall-encoding
--
-- #dhall-encoding#
--
-- Instances for `Dhall.FromDhall` and `Dhall.ToDhall` type classes are
-- provided. Values of `Ternary` are encoded as @Optional Bool@ in Dhall, which
-- corresponds to @`Maybe` `Bool`@ in Haskell. To be more specific, the
-- following table represents how `Ternary` values are encoded:
--
-- > ---------|------------
-- >  Haskell | Dhall
-- > ---------|------------
-- >  False   | Some False
-- >  Unknown | None Bool
-- >  True    | Some True
-- > ---------|------------
--
-- For more information see "Dhall" module of [@dhall@ package
-- ](https://hackage.haskell.org/package/dhall).

-- ----------------------------------------------------------------------------

-- $binary-encoding
--
-- #binary-encoding#
--
-- Instance for the `Data.Binary.Binary` type class is provided. Values of
-- `Ternary` are encoded as `Int8` values using `toInt8` and `fromInt8`
-- functions. To be more specific, the following table represents how `Ternary`
-- values are encoded:
--
-- > ---------|--------
-- >  Haskell | Binary
-- > ---------|--------
-- >  False   | -1
-- >  Unknown |  0
-- >  True    | +1
-- > ---------|--------
--
-- For more information see "Data.Binary" module of [@binary@ package
-- ](https://hackage.haskell.org/package/binary).

-- ----------------------------------------------------------------------------

-- $usage-examples
--
-- #usage-examples#
--
-- Use cases for `Ternary` cover wide variety of applications. However, there
-- are few very obvious ones:
--
-- *   Those problems where /three-valued logic/ fits.
--
-- *   Anything that uses @`Maybe` `Bool`@ and `Unknown` fits the semantics
--     better than `Nothing`. This especially applies to cases like
--     @`Maybe` (`Maybe` `Bool`)@ where meaning of each `Maybe` denotes
--     something else.
--
-- *   Cases where the semantics of `Ternary` data constructors fit and using a
--     custom type would be overkill. This may include creation of newtypes.

-- ----------------------------------------------------------------------------

-- $alternative-names-and-newtypes
--
-- #alternative-names-and-newtypes#
--
-- There is a lot of situations where types isomorphic to `Ternary` are
-- required. This includes a lot of cases where they also preserve its
-- /three-valued logic/ nature, however, the names do not necessary fit the
-- domain. Type aliases and pattern synonyms can be used to make it fit better:
--
-- @
-- {-\# LANGUAGE [PatternSynonyms](https://ghc.gitlab.haskell.org/ghc/doc/users_guide/exts/pattern_synonyms.html) \#-}
-- module {-…-}
--   where
--
-- import "Data.Ternary"
--
-- type ColourPreference = `Ternary`
--
-- pattern Always :: ColourPreference
-- pattern Always = `True`
--
-- pattern Auto :: ColourPreference
-- pattern Auto = `Unknown`
--
-- pattern Never :: ColourPreference
-- pattern Never = `False`
--
-- {-\# [COMPLETE](https://ghc.gitlab.haskell.org/ghc/doc/users_guide/exts/pragmas.html#complete-pragmas) Always, Auto, Never \#-}
-- @
--
-- The downside of this approach is that it shares all instances with `Ternary`
-- data type. In most cases it is better to use newtypes and derive only
-- required instances:
--
-- @
-- {-\# LANGUAGE [DeriveGeneric](https://ghc.gitlab.haskell.org/ghc/doc/users_guide/exts/generics.html) \#-}
-- {-\# LANGUAGE [DerivingStrategies](https://ghc.gitlab.haskell.org/ghc/doc/users_guide/exts/deriving_strategies.html) \#-}
-- {-\# LANGUAGE [GeneralisedNewtypeDeriving](https://ghc.gitlab.haskell.org/ghc/doc/users_guide/exts/newtype_deriving.html) \#-}
-- {-\# LANGUAGE [PatternSynonyms](https://ghc.gitlab.haskell.org/ghc/doc/users_guide/exts/pattern_synonyms.html) \#-}
-- module {-…-}
--   where
--
-- import "Data.Ternary"
-- import {-…-}
-- {-…-}
--
-- newtype ColourPreference = ColourPreference
--     { toTernary :: `Ternary`
--     }
--   deriving stock (`GHC.Generics.Generic`)
--   deriving newtype (`Data.Eq.Eq`, `Data.Ord.Ord`)
--   deriving newtype (`Data.Hashable.Hashable`)
--   deriving newtype (`Algebra.Heyting.Heyting`, `Algebra.Lattice.Lattice`)
--   deriving newtype (`Algebra.Lattice.BoundedJoinSemiLattice`, `Algebra.Lattice.BoundedMeetSemiLattice`)
--   {-…-}
--
-- pattern Always :: ColourPreference
-- pattern Always = ColourPreference `True`
--
-- pattern Auto :: ColourPreference
-- pattern Auto = ColourPreference `Unknown`
--
-- pattern Never :: ColourPreference
-- pattern Never = ColourPreference `False`
--
-- {-\# [COMPLETE](https://ghc.gitlab.haskell.org/ghc/doc/users_guide/exts/pragmas.html#complete-pragmas) Always, Auto, Never \#-}
--
-- instance `Text.Show.Show` ColourPreference where
--     `Text.Show.showsPrec` :: `Int` -> ColourPreference -> `Text.Show.ShowS`
--     `Text.Show.showsPrec` _ = `Text.Show.showString` `Data.Function..` \\case
--         Never  -> \"Never\"
--         Auto   -> \"Auto\"
--         Always -> \"Always\"
-- @
--
-- The above example covers a very common pattern among command line
-- applications and it's not the only one where the @Never | Auto | Always@
-- pattern appears. For example, using pagination, using terminal features, and
-- similar.

-- ----------------------------------------------------------------------------

-- $command-line-options
--
-- #command-line-options#
--
-- @
-- {-\# LANGUAGE [BlockArguments](https://ghc.gitlab.haskell.org/ghc/doc/users_guide/exts/block_arguments.html) \#-}
-- {-\# LANGUAGE [ImportQualifiedPost](https://ghc.gitlab.haskell.org/ghc/doc/users_guide/exts/import_qualified_post.html) \#-}
-- {-\# LANGUAGE [MultiWayIf](https://ghc.gitlab.haskell.org/ghc/doc/users_guide/exts/multiway_if.html) \#-}
-- module {-…-}
--   where
--
-- import Data.Ternary (`Ternary`(`MkTernary`))
-- import Data.Ternary qualified as Ternary
-- import Options.Applicative qualified as Options
--     -- [optparse-applicative library](https://hackage.haskell.org/package/optparse-applicative)
--
--
-- data CommandLineParams = CommandLineParams
--     { dryRun :: `Ternary`
--     , {-…-}
--     , colour :: `Maybe` `Ternary`
--     -- ^ User preferences for using colours as specified using command-line
--     -- options.
--     --
--     -- [`Data.Maybe.Nothing`]:
--     --   Use configured default.
--     -- [`Data.Maybe.Just` `True`]:
--     --   Always use colours.
--     -- [`Data.Maybe.Just` `Unknown`]:
--     --   Figure out if output supports colours and use them only if it does.
--     -- [`Data.Maybe.Just` `False`]:
--     --   Never use colours.
--     , {-…-}
--     {-…-}
--     }
--
-- options :: Options.Parser CommandLineParams
-- options = do
--     {-…-}
--     -- [--[no-]dry-run]
--     dryRun \<- `MkTernary` `Data.Functor.<$>` `Control.Applicative.optional` do
--         Options.flag' "Data.Bool".`Bool.True`
--             (Options.long \"dry-run\")
--             `Control.Applicative.<|>` Options.flag' "Data.Bool".`Bool.False`
--                 (Options.long \"no-dry-run\")
--     {-…-}
--     -- [--colour=WHEN|--no-colour]
--     colour \<- `Control.Applicative.optional` do
--         Options.option parseColour
--             (Options.long \"colour\" `Data.Semigroup.<>` Options.metavar \"WHEN\")
--             `Control.Applicative.<|>` Options.flag' `False`
--                 (Options.long \"no-colour\")
--     {-…-}
--
--     `Control.Applicative.pure` CommandLineParams{..}
--   where
--     parseColour :: Options.ReadM `Ternary`
--     parseColour = Options.maybeReader \\s -> if
--       | s `==` \"always\" -> `Data.Maybe.Just` `True`
--       | s `==` \"auto\"   -> `Data.Maybe.Just` `Unknown`
--       | s `==` \"never\"  -> `Data.Maybe.Just` `False`
--       | `Data.Bool.otherwise`     -> `Nothing`
-- @
--
-- In the example above, notice the use of @`Maybe` `Ternary`@. If `Bool` was
-- used directly we would have had @`Maybe` (`Maybe` `Bool`)@, which makes it
-- confusing to understand which layer of `Maybe` means what. Using `Ternary`
-- provides better semantics in this case.

-- ----------------------------------------------------------------------------

-- $see-also
--
-- #see-also#
--
-- * [Wikipedia: Three-valued logic
--   ](https://en.wikipedia.org/wiki/Three-valued_logic)
--
-- * [Wikipedia: Heyting algebra](https://en.wikipedia.org/wiki/Heyting_algebra)
--
-- * [Wikipedia: Lattice](https://en.wikipedia.org/wiki/Lattice_%28order%29)
--
-- * [Wikipedia: Boolean algebra
--   ](https://en.wikipedia.org/wiki/Boolean_algebra_%28structure%29)
--
-- * [Wikipedia: Absorption law](http://en.wikipedia.org/wiki/Absorption_law)
--
-- * [Wikipedia: Exclusive or](https://en.wikipedia.org/wiki/Exclusive_or)
--
-- * [GHC User’s Guide: 6.7.4. Pattern synonyms
--   ](https://ghc.gitlab.haskell.org/ghc/doc/users_guide/exts/pattern_synonyms.html)
