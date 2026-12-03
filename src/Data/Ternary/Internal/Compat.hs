{-# LANGUAGE CPP #-}
{-# OPTIONS_HADDOCK hide, prune #-}
-- |
-- Module:      Data.Ternary.Internal.Compat
-- Description: Compatibility module to allow broader range of dependencies
-- Copyright:   (c) 2026 Peter Trško
-- License:     BSD3
--
-- Maintainer:  peter.trsko@gmail.com
-- Stability:   experimental
-- Portability: GHC specific language extensions.
--
-- __TL;DR:__ Compatibility module to allow broader range of dependencies.
module Data.Ternary.Internal.Compat
    ( type List
    )
  where

#if MIN_VERSION_base(4,20,0)
import Data.List (type List, )
#elif MIN_VERSION_base(4,18,0)
import GHC.List (type List, )
#endif


#if !MIN_VERSION_base(4, 18, 0)
-- Base library <4.18 doesn't export the `List` data type at all.

-- | Alias for the builtin list type.
type List = []
#endif
