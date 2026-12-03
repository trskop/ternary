{-# OPTIONS_HADDOCK hide, prune #-}
-- |
-- Module:      Data.Ternary.Internal.Coerce
-- Description: Various type coercion utilities
-- Copyright:   (c) 2026 Peter Trško
-- License:     BSD3
--
-- Maintainer:  peter.trsko@gmail.com
-- Stability:   experimental
-- Portability: GHC specific language extensions.
--
-- __TL;DR:__ Various type coercion utilities used by this library.
module Data.Ternary.Internal.Coerce
    (
      (#.)
    , (.#)
    , ($#)
    )
  where

import Data.Coerce (Coercible, coerce, )


infixr 9 #.
(#.) :: Coercible b c => (b -> c) -> (a -> b) -> a -> c
(#.) _ = coerce
{-# INLINE (#.) #-}

infixr 9 .#
(.#) :: Coercible a b => (b -> c) -> (a -> b) -> a -> c
f .# _ = coerce f
{-# INLINE (.#) #-}

infixr 0 $#
($#) :: Coercible a b => (a -> b) -> a -> b
($#) _ = coerce
{-# INLINE ($#) #-}
