{-# LANGUAGE CPP #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

-- |
-- Copyright: © 2022–2026 Jonathan Knowles
-- License: Apache-2.0
--
module Test.Common
    ( prop
    ) where

import Prelude

import Data.Text
    ( Text )
import GHC.Stack
    ( HasCallStack )
import Numeric.Natural
    ( Natural )
import Test.Hspec
    ( Spec, it )
import Test.QuickCheck
    ( Arbitrary (..)
    , CoArbitrary (..)
    , Function (..)
    , Property
    , Testable
    , arbitrarySizedNatural
    , checkCoverage
    , coarbitraryIntegral
    , coarbitraryShow
    , frequency
    , functionIntegral
    , functionShow
    , listOf
    , shrinkIntegral
    )

import qualified Data.Text as Text
import qualified Test.QuickCheck as QC

--------------------------------------------------------------------------------
-- Arbitrary instances
--------------------------------------------------------------------------------

#if !MIN_VERSION_QuickCheck(2,17,0)
instance Arbitrary Natural where
    arbitrary = arbitrarySizedNatural
    shrink = shrinkIntegral
#endif

#if !MIN_VERSION_QuickCheck(2,18,0)
instance CoArbitrary Natural where
    coarbitrary = coarbitraryIntegral
#endif

#if !MIN_VERSION_QuickCheck(2,18,0)
instance Function Natural where
    function = functionIntegral
#endif

instance Arbitrary Text where
    arbitrary = Text.pack <$> listOf genChar
      where
        genChar = frequency
            [ (64, pure 'a')
            , (16, pure 'b')
            , ( 4, pure 'c')
            , ( 1, pure 'd')
            ]

instance CoArbitrary Text where
    coarbitrary = coarbitraryShow

instance Function Text where
    function = functionShow

--------------------------------------------------------------------------------
-- Utilities
--------------------------------------------------------------------------------

-- | Specifies a property with the given name.
--
-- The 'HasCallStack' constraint lets hspec report where a property is
-- specified if it fails.
--
prop :: (HasCallStack, Testable t) => String -> t -> Spec
prop name = it name . property

property :: Testable t => t -> Property
property = checkCoverage . QC.property
