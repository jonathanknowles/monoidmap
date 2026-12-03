{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_GHC -O -fplugin=Test.Inspection.Plugin #-}
{- HLINT ignore "Use camelCase" -}

-- |
-- Copyright: © 2022–2026 Jonathan Knowles
-- License: Apache-2.0
--
-- Inspection tests for internal implementations of 'MonoidMap' functions.
--
-- When a 'MonoidMap' function has an alternative internal implementation for
-- a particular type, we check which implementation the function compiles to.
--
module Main where

import Prelude

import Data.MonoidMap.Internal.NonNullMap
    ( NonNullMap )
import Test.Inspection
    ( inspect, (===) )

import qualified Data.MonoidMap.Internal.NonNullMap as NonNullMap
import qualified Data.MonoidMap.Internal.NonNullMap.FromList as FromList

main :: IO ()
main = pure ()

--------------------------------------------------------------------------------
-- fromList
--------------------------------------------------------------------------------

fromList_listValues_expected :: [(Int, [Int])] -> NonNullMap Int [Int]
fromList_listValues_expected = FromList.fromList_foldl1_fromListWith

fromList_listValues_observed :: [(Int, [Int])] -> NonNullMap Int [Int]
fromList_listValues_observed = NonNullMap.fromList

inspect $ 'fromList_listValues_expected === 'fromList_listValues_observed
