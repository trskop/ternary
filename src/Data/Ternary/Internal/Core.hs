{-# OPTIONS_HADDOCK hide #-}
-- |
-- Module:      Data.Ternary.Internal.Core
-- Description: Core definitons of three-valued logic
-- Copyright:   (c) 2026 Peter Trško
-- License:     BSD3
--
-- Maintainer:  peter.trsko@gmail.com
-- Stability:   experimental
-- Portability: GHC specific language extensions.
--
-- __TL;DR:__ Core definitons of /three-valued logic/. Purpose of this module
-- is to be imported by other modules of this library.
module Data.Ternary.Internal.Core
    ( Ternary(False, True, Unknown, IsBool, MkTernary)
    , toMaybe

    , and
    , or
    , not
    , xor

    , fromInt
    , toInt
    , fromInt8
    , toInt8
    )
  where

import Prelude (Bounded(maxBound, minBound), )
import Prelude qualified (Enum(..), error, )

import Control.Applicative (empty, pure, )
import Data.Bool (Bool, )
import Data.Bool qualified as Bool (Bool(False, True), )
import Data.Data (Data, )
import Data.Eq (Eq, )
import Data.Function ((.), const, id, )
import Data.Functor ((<&>), )
import Data.Int (Int, Int8, )
import Data.Maybe (Maybe(Just, Nothing), )
import Data.Ord (Ord(compare), Ordering(EQ, GT, LT), )
import Data.Semigroup ((<>), )
import GHC.Generics (Generic, )
import Text.Read (Read, ReadS, ReadPrec, )
import Text.Read qualified as Read
    ( Read(readList, readListPrec, readPrec)
    , Lexeme(Ident)
    , lexP
    , parens
    , readListDefault
    , readListPrecDefault
    )
import Text.Show (Show(show, showsPrec), ShowS, showString, )

import Algebra.Heyting (Heyting((==>), neg), )
import Algebra.Lattice
    ( BoundedJoinSemiLattice(bottom)
    , BoundedMeetSemiLattice(top)
    , Lattice((/\), (\/))
    )
import Control.DeepSeq (NFData(rnf), )
import Data.Aeson (FromJSON, ToJSON, )
import Data.Binary (Binary, )
import Data.Binary qualified as Binary (Binary(get, put), Get, Put, )
import Data.Hashable (Hashable(hash, hashWithSalt), defaultHashWithSalt, )
import Dhall (FromDhall, ToDhall, )
import Test.QuickCheck qualified as QuickCheck
    ( Arbitrary(arbitrary, shrink)
    , CoArbitrary(coarbitrary)
    , Function(function)
    , Gen
    , chooseInt
    , functionMap
    , variant
    )
import Test.QuickCheck.Function (type (:->), )

import Data.Ternary.Internal.Compat (type List, )

{- HLINT ignore "Avoid lambda" -}
{- HLINT ignore "Redundant lambda" -}


-- | Representation of ternary logic that natively supports multiple
-- representations.
--
-- Internally the logical value is represented as @(`Maybe` `Bool`)@ to allow
-- an easy switch between multiple representations with similar structure. For
-- more information see documentation in /Constructors and pattern synonyms/
-- section of "Data.Ternary#constructors-and-pattern-synonyms" module as well
-- as the list of bundled pattern synonyms.
--
-- === Properties:
--
-- @
-- `toMaybe` `.` `MkTernary` = `id`
-- `MkTernary` `.` `toMaybe` = `id`
-- @
--
-- @
-- `toMaybe` `.` `IsBool`   = `Just`
-- `toMaybe` `.` `Data.Ternary.fromBool` = `Just`
-- @
--
-- @
-- `toMaybe` `.` `Data.Ternary.fromMaybe` = `id`
-- `Data.Ternary.fromMaybe` `.` `toMaybe` = `id`
-- @
--
-- === __Usage examples:__
--
-- >>> :set -XImportQualifiedPost
-- >>> import Data.Bool qualified as Bool
-- >>> MkTernary (Just Bool.False)
-- False
-- >>> MkTernary Nothing
-- Unknown
-- >>> MkTernary (Just Bool.True)
-- True
--
-- >>> toMaybe False
-- Just Bool.False
-- >>> toMaybe Unknown
-- Nothing
-- >>> toMaybe True
-- Just Bool.True
--
-- >>> :set -XImportQualifiedPost
-- >>> import Data.Bool qualified as Bool
-- >>> IsBool Bool.False
-- False
-- >>> IsBool Bool.True
-- True
--
-- >>> fromBool Bool.False
-- False
-- >>> fromBool Bool.True
-- True
newtype Ternary = MkTernary
    -- ^ Data constructor that allows use of @(`Maybe` `Bool`)@ representation
    -- where `Nothing` corresponds to `Unknown`.
    { toMaybe :: Maybe Bool
    -- ^ /O(1)/ Convert `Ternary` value to @(`Maybe` `Bool`)@ representation by
    -- mapping `Unknown` to `Nothing`.
    --
    -- See documentation of `Data.Ternary.fromMaybe` and `MkTernary` for more
    -- information.
    }
  deriving stock (Data, Eq, Generic)
  deriving newtype
    ( FromDhall
    -- ^ See documentation in /Data format encoding/ section of
    -- "Data.Ternary#data-encoding" module.
    , ToDhall
    -- ^ See documentation in /Data format encoding/ section of
    -- "Data.Ternary#data-encoding" module.
    )
  deriving newtype
    ( FromJSON
    -- ^ See documentation in /Data format encoding/ section of
    -- "Data.Ternary#data-encoding" module.
    , ToJSON
    -- ^ See documentation in /Data format encoding/ section of
    -- "Data.Ternary#data-encoding" module.
    )

-- | Corresponds to standard @"Data.Bool".`Bool.True`@ value as known from
-- `Bool`.
pattern True :: Ternary
pattern True = MkTernary (Just Bool.True)

-- | Corresponds to standard @"Data.Bool".`Bool.False`@ value as known from
-- `Bool`.
pattern False :: Ternary
pattern False = MkTernary (Just Bool.False)

-- | Represents unknown, unknowable, undecidable, or irrelevant value. This
-- doesn't match a `Bool` value.
pattern Unknown :: Ternary
pattern Unknown = MkTernary Nothing

-- | `Ternary` values that correspond to `Bool` values.
pattern IsBool :: Bool -> Ternary
pattern IsBool b = MkTernary (Just b)

{-# COMPLETE True, False, Unknown #-}
{-# COMPLETE IsBool, Unknown #-}

-- | See documentation in /Show and Read/ section of
-- "Data.Ternary#show-and-read" module.
instance Show Ternary where
    showsPrec :: Int -> Ternary -> ShowS
    showsPrec _ = showString . \case
        False   -> "False"
        Unknown -> "Unknown"
        True    -> "True"

-- | See documentation in /Show and Read/ section of
-- "Data.Ternary#show-and-read" module.
instance Read Ternary where
    readPrec :: ReadPrec Ternary
    readPrec = Read.parens do
        Read.Ident s <- Read.lexP
        case s of
           "False"   -> pure False
           "True"    -> pure True
           "Unknown" -> pure Unknown
           _         -> empty

    readListPrec :: ReadPrec (List Ternary)
    readListPrec = Read.readListPrecDefault

    readList :: ReadS (List Ternary)
    readList = Read.readListDefault

-- | See documentation in /Ordering/ section of "Data.Ternary#ordering" module.
instance Ord Ternary where
    compare :: Ternary -> Ternary -> Ordering
    compare = \x y -> toInt x `compare` toInt y

-- | See documentation in /Enum and Bounded/ section of
-- "Data.Ternary#enum-and-bounded" module.
instance Bounded Ternary where
    maxBound, minBound :: Ternary
    maxBound = True
    minBound = False

-- | See documentation in /Enum and Bounded/ section of
-- "Data.Ternary#enum-and-bounded" module.
--
-- __WARNING:__ Many methods of the `Prelude.Enum` type class are partial. Rule
-- of thumb is that any method that uses `Prelude.toEnum` in its definition is
-- partial.
instance Prelude.Enum Ternary where
    toEnum :: Int -> Ternary
    toEnum = \case
        0 -> False
        1 -> Unknown
        2 -> True
        n -> Prelude.error
            (  "Enum.toEnum @Ternary: " <> show n
            <> ": tag is outside of enumeration's range {0, 1, 2}"
            )

    fromEnum :: Ternary -> Int
    fromEnum = \case
        False   -> 0
        Unknown -> 1
        True    -> 2

instance NFData Ternary where
    rnf :: Ternary -> ()
    rnf (MkTernary x) = rnf x

-- | See documentation in /Three-valued logical operations/ section of
-- "Data.Ternary#logic-operations" module.
instance Lattice Ternary where
    (/\) :: Ternary -> Ternary -> Ternary
    (/\) = and

    (\/) :: Ternary -> Ternary -> Ternary
    (\/) = or

-- | See documentation in /Three-valued logical operations/ section of
-- "Data.Ternary#logic-operations" module.
instance BoundedMeetSemiLattice Ternary where
    top :: Ternary
    top = True

-- | See documentation in /Three-valued logical operations/ section of
-- "Data.Ternary#logic-operations" module.
instance BoundedJoinSemiLattice Ternary where
    bottom :: Ternary
    bottom = False

-- | See documentation in /Three-valued logical operations/ section of
-- "Data.Ternary#logic-operations" module.
--
-- Defines implication as @x ⇒ y = ¬x ∨ y@ (or @x `==>` y = `neg` x `\/` y@
-- in Haskell terms).
instance Heyting Ternary where
    (==>) :: Ternary -> Ternary -> Ternary
    (==>) = \x y -> not x \/ y

    neg :: Ternary -> Ternary
    neg = not

-- | __WARNING:__ Hash of a `Ternary` value differs from hassing the underlying
-- @`Maybe` `Bool`@ value. In other words:
--
-- @
-- ∃(x :: `Maybe` `Bool`). `hash` (`MkTernary` x) ≠ `hash` x
-- @
instance Hashable Ternary where
    -- Intentionally avoiding newtype deriving so that the hashing is
    -- consistent with other enumeration types instead of using `Maybe Bool`.
    hash :: Ternary -> Int
    hash = Prelude.fromEnum

    hashWithSalt :: Int -> Ternary -> Int
    hashWithSalt = defaultHashWithSalt

-- | Generate a random `Ternary` value with equal probability for each
-- data constructor.
instance QuickCheck.Arbitrary Ternary where
    arbitrary :: QuickCheck.Gen Ternary
    arbitrary = QuickCheck.chooseInt (0, 2) <&> \case
        -- Notice that this mapping is the same as `toEnum`.
        0 -> False
        1 -> Unknown
        2 -> True
        n -> Prelude.error
            (   "QuickCheck.arbitrary @Ternary: " <> show n
            <>  ": impossible case, only values in the {0, 1, 2} range should\
                \ be possible"
            )

    shrink :: Ternary -> List Ternary
    shrink = \case
        False   -> []
        Unknown -> [False]
        True    -> [False, Unknown]

instance QuickCheck.CoArbitrary Ternary where
    coarbitrary :: Ternary -> QuickCheck.Gen a -> QuickCheck.Gen a
    coarbitrary = QuickCheck.variant @Int . \case
        -- Notice that this mapping is the same as `fromEnum`.
        False   -> 0
        Unknown -> 1
        True    -> 2

instance QuickCheck.Function Ternary where
    function :: (Ternary -> b) -> (Ternary :-> b)
    function = QuickCheck.functionMap toMaybe MkTernary

-- | See documentation in /Data format encoding/ section of
-- "Data.Ternary#data-encoding" module.
instance Binary Ternary where
    put :: Ternary -> Binary.Put
    put = Binary.put . toInt8

    get :: Binary.Get Ternary
    get = Binary.get <&> fromInt8

-- | /O(1)/ Logical AND operation of /three-valued logic/. Consider using
-- @("Algebra.Lattice".`/\`)@ for infix operator instead.
--
-- === Truth table:
--
-- > -----------|-----------------------------
-- >  x `and` y | y
-- > -----------|---------|---------|---------
-- >  x         | False   | Unknown | True
-- > -----------|---------|---------|---------
-- >  False     | False   | False   | False
-- >  Unknown   | False   | Unknown | Unknown
-- >  True      | False   | Unknown | True
-- > -----------|---------|---------|---------
--
-- === Properties:
--
-- /Idempotency law/:
--
-- @
-- x \``and`\` x = x
-- @
--
-- /Commutativity law/:
--
-- @
-- x \``and`\` y ≡ y \``and`\` x
-- @
--
-- /Associativity law/:
--
-- @
-- x \``and`\` (y \``and`\` z) ≡ (x \``and`\` y) \``and`\` z
-- @
--
-- /Absorption law/:
--
-- @
-- a \``or`\` (a \``and`\` b) ≡ a
-- a \``and`\` (a \``or`\` b) ≡ a
-- @
--
-- === Notes:
--
-- *   This definition conflicts with the function of the same name exported by
--     "Data.Foldable", "Data.List", and re-exported by "Prelude". See
--     documentation in /Importing/ section of "Data.Ternary#importing" module
--     to understand how to resolve this.
--
-- *   Be aware that this function conflicts with the function of the same name
--     exported by "Data.Foldable" as well as "Prelude".
--
-- === See also:
--
-- * Documentation of @("Algebra.Lattice".`/\`)@ method.
-- * [Wikipedia: Three-valued logic](https://en.wikipedia.org/wiki/Three-valued_logic)
-- * [Wikipedia: Absorption law](http://en.wikipedia.org/wiki/Absorption_law)
and :: Ternary -> Ternary -> Ternary
True  `and` True  = True
False `and` _     = False
_     `and` False = False
_     `and` _     = Unknown
infixr 3 `and`

-- | /O(1)/ Logical OR operation of /three-valued logic/. Consider using
-- @("Algebra.Lattice".`\/`)@ for infix operator instead.
--
-- === Truth table:
--
-- > -----------|-----------------------------
-- >  x `or` y  | y
-- > -----------|---------|---------|---------
-- >  x         | False   | Unknown | True
-- > -----------|---------|---------|---------
-- >  False     | False   | Unknown | True
-- >  Unknown   | Unknown | Unknown | True
-- >  True      | True    | True    | True
-- > -----------|---------|---------|---------
--
-- === Properties:
--
-- /Idempotency law/:
--
-- @
-- x \``or`\` x = x
-- @
--
-- /Commutativity law/:
--
-- @
-- x \``or`\` y ≡ y \``or`\` x
-- @
--
-- /Associativity law/:
--
-- @
-- x \``or`\` (y \``or`\` z) ≡ (x \``or`\` y) \``or`\` z
-- @
--
-- /Absorption law/:
--
-- @
-- a \``or`\` (a \``and`\` b) ≡ a
-- a \``and`\` (a \``or`\` b) ≡ a
-- @
--
-- === Notes:
--
-- *   This definition conflicts with the function of the same name exported by
--     "Data.Foldable", "Data.List", and re-exported by "Prelude". See
--     documentation in /Importing/ section of "Data.Ternary#importing" module
--     to understand how to resolve this.
--
-- *   Be aware that this function conflicts with the function of the same name
--     exported by "Data.Foldable" as well as "Prelude".
--
-- === See also:
--
-- * Documentation of @("Algebra.Lattice".`\/`)@ method.
-- * [Wikipedia: Three-valued logic](https://en.wikipedia.org/wiki/Three-valued_logic)
-- * [Wikipedia: Absorption law](http://en.wikipedia.org/wiki/Absorption_law)
or :: Ternary -> Ternary -> Ternary
False `or` False = False
True  `or` _     = True
_     `or` True  = True
_     `or` _     = Unknown
infixr 2 `or`

-- | /O(1)/ Logical negation operation. Consider using
-- @"Algebra.Heyting".`neg`@ instead.
--
-- === Truth table:
--
-- > ---------------------
-- >   Logical negation
-- > -----------|---------
-- >  x         | not x
-- > -----------|---------
-- >  False     | True
-- >  Unknown   | Unknown
-- >  True      | False
-- > -----------|---------
--
-- === Notes:
--
-- *   This definition conflicts with the function of the same name exported by
--     "Data.Bool" and is re-exported by "Prelude". See documentation in
--     /Importing/ section of "Data.Ternary#importing" module to understand how
--     to resolve this.
--
-- === See also:
--
-- * Documentation of @"Algebra.Heyting".`neg`@ method.
-- * [Wikipedia: Three-valued logic](https://en.wikipedia.org/wiki/Three-valued_logic)
not :: Ternary -> Ternary
not = \case
    False   -> True
    Unknown -> Unknown
    True    -> False

-- | /O(1)/ Exclusive disjunction operation. It is also known as \"exclusive
-- or.\"
--
-- === Truth table:
--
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
-- === Simplified definition:
--
-- @
-- `False`   \``xor`\` x = x
-- `True`    \``xor`\` x = `neg` x
-- `Unknown` \``xor`\` _ = `Unknown`
-- @
--
-- === Properties:
--
-- @
-- x \``xor`\` y = `neg` (x `Algebra.Heyting.<=>` y)
-- @
--
-- @
-- x \``xor`\` y = `neg` ((x `==>` y) `/\` (y `==>` x))
-- @
--
-- @
-- x \``xor`\` y = `neg` (x `==>` y) `\/` `neg` (y `==>` x)
-- @
--
-- === __Usage examples:__
--
-- >>> False `xor` False
-- False
-- >>> False `xor` True
-- True
-- >>> Unknown `xor` False
-- Unknown
--
-- === See also:
--
-- * [Wikipedia: Exclusive or](https://en.wikipedia.org/wiki/Exclusive_or)
-- * [Wikipedia: Three-valued logic](https://en.wikipedia.org/wiki/Three-valued_logic)
xor :: Ternary -> Ternary -> Ternary
xor = \case
    False   -> id
    Unknown -> const Unknown
    True    -> neg

infixr 5 `xor`

-- | /O(1)/ Convert `Ternary` into /balanced ternary/ representation.
--
-- The reason for having a separate `Int8` function is because it is commonly
-- used for binary encoding.
--
-- === Truth table:
--
-- > ---------|---------
-- >  x       | toInt8 x
-- > ---------|---------
-- >  False   | -1
-- >  Unknown |  0
-- >  True    | +1
-- > ---------|---------
--
-- === Properties:
--
-- @
-- `fromInt8` `.` `toInt8` = `id`
-- `toInt8` `.` `fromInt8` = `Prelude.signum`
-- @
--
-- @
-- `toInt8` = `Data.Ternary.toIntegral` \@`Int8`
-- @
--
-- === __Usage examples:__
--
-- >>> toInt8 False
-- -1
-- >>> toInt8 Unknown
-- 0
-- >>> toInt8 True
-- 1
toInt8 :: Ternary -> Int8
toInt8 = \case
    False   -> -1
    Unknown ->  0
    True    ->  1

-- | /O(1)/ Smart constructor that turns negative values to `False`, positive
-- values to `True` and zero (@0@) to `Unknown`.
--
-- The reason for having a separate `Int8` function is because it is commonly
-- used for binary encoding.
--
-- === Truth table:
--
-- > ----------------|------------
-- >  x :: Int8      | fromInt8 x
-- > ----------------|------------
-- >  [minBound, -1] | False
-- >  0              | Unknown
-- >  [1, maxBound]  | True
-- > ----------------|------------
--
-- === Properties:
--
-- @
-- `fromInt8` `.` `toInt8` = `id`
-- `toInt8` `.` `fromInt8` = `Prelude.signum`
-- @
--
-- @
-- `fromInt` = `Data.Ternary.fromIntegral` \@`Int8`
-- @
--
-- === __Usage examples:__
--
-- >>> fromInt8 42
-- True
-- >>> fromInt8 1
-- True
-- >>> fromInt8 0
-- Unknown
-- >>> fromInt8 -1
-- False
-- >>> fromInt8 -42
-- False
fromInt8 :: Int8 -> Ternary
fromInt8 n = case compare n 0 of
    LT -> False
    EQ -> Unknown
    GT -> True

-- | /O(1)/ Convert `Ternary` into /balanced ternary/ representation.
--
-- === Truth table:
--
-- > ---------|---------
-- >  x       | toInt x
-- > ---------|---------
-- >  False   | -1
-- >  Unknown |  0
-- >  True    | +1
-- > ---------|---------
--
-- === Properties:
--
-- @
-- `fromInt` `.` `toInt` = `id`
-- `toInt` `.` `fromInt` = `Prelude.signum`
-- @
--
-- @
-- `toInt` = `Data.Ternary.toIntegral` \@`Int`
-- @
--
-- === __Usage examples:__
--
-- >>> toInt False
-- -1
-- >>> toInt Unknown
-- 0
-- >>> toInt True
-- 1
toInt :: Ternary -> Int
toInt = \case
    False   -> -1
    Unknown ->  0
    True    ->  1

-- | /O(1)/ Smart constructor that turns negative values to `False`, positive
-- values to `True` and zero (@0@) to `Unknown`.
--
-- === Truth table:
--
-- > ----------------|-----------
-- >  x :: Int       | fromInt x
-- > ----------------|-----------
-- >  [minBound, -1] | False
-- >  0              | Unknown
-- >  [1, maxBound]  | True
-- > ----------------|-----------
--
-- === Properties:
--
-- @
-- `fromInt` `.` `toInt` = `id`
-- `toInt` `.` `fromInt` = `Prelude.signum`
-- @
--
-- @
-- `fromInt` = `Data.Ternary.fromIntegral` \@`Int`
-- @
--
-- === __Usage examples:__
--
-- >>> fromInt 42
-- True
-- >>> fromInt 1
-- True
-- >>> fromInt 0
-- Unknown
-- >>> fromInt -1
-- False
-- >>> fromInt -42
-- False
fromInt :: Int -> Ternary
fromInt n = case compare n 0 of
    LT -> False
    EQ -> Unknown
    GT -> True
