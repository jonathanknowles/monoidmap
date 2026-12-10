-- |
-- Copyright: © 2022–2026 Jonathan Knowles
-- License: Apache-2.0
--
module Benchmark.Get
    ( benchmark )
    where

import Benchmark.Common
    ( compareImplementationsWith )
import Data.Bool
    ( Bool )
import Data.Function
    ( ($) )
import Data.Int
    ( Int )
import Data.List
    ( filter, foldl' )
import Data.Map.Strict
    ( Map )
import Data.Monoid
    ( Monoid (mempty), Sum (Sum) )
import Data.MonoidMap.Internal.NonNullMap
    ( NonNullMap )
import Data.Semigroup
    ( Semigroup ((<>)) )
import Prelude
    ( even, odd, (^) )
import Test.Tasty.Bench
    ( Benchmark, bgroup )

import qualified Data.Map.Strict as Map
import qualified Data.MonoidMap.Internal.NonNullMap as NonNullMap
import qualified Data.MonoidMap.Internal.NonNullMap.Get as Get

benchmark :: Benchmark
benchmark =
    bgroup "get" $
    compareImplementationsWith getAll
        ("get", NonNullMap.get)
        getCases
        Get.implementations

getCases =
    [ ("all keys present (even)", (keys_even, mm_keys_even))
    , ("all keys present (odd)",  (keys_odd,  mm_keys_odd))
    , ("no keys present (even)",  (keys_even, mm_keys_odd))
    , ("no keys present (odd)",   (keys_odd,  mm_keys_even))
    ]

minNatural :: Int
minNatural = 1

-- This value was chosen experimentally. It's high enough to generate maps
-- of a reasonable depth, but low enough for timings to be stable from one
-- run to the next.
--
maxNatural :: Int
maxNatural = 2 ^ (10 :: Int)

keys_even = filter even [minNatural .. maxNatural]
keys_odd  = filter odd  [minNatural .. maxNatural]

-- Maps in which different subsets of keys have 'null' values:
--
om_null_even = mapWithNullIf even :: Map Int (Sum Int)
om_null_odd  = mapWithNullIf odd  :: Map Int (Sum Int)

-- Map with keys that are all even:
--
mm_keys_even = NonNullMap.fromMap om_null_odd

-- Map with keys that are all odd:
--
mm_keys_odd  = NonNullMap.fromMap om_null_even

-- Gets the values associated with all of the given keys, and combines them
-- into a single value.
--
-- This function is marked with `NOINLINE` in order to ensure that every
-- implementation of 'get' is called from exactly the same loop.
--
-- Otherwise, the compiler could compile a separate copy of the loop for
-- each implementation, and differences between the copies could outweigh
-- differences between the implementations themselves.
--
getAll
    :: (Int -> NonNullMap Int (Sum Int) -> Sum Int)
    -> ([Int], NonNullMap Int (Sum Int))
    -> Sum Int
getAll get (ks, m) = foldl' (\v k -> v <> get k m) mempty ks
{-# NOINLINE getAll #-}

-- A map from keys [minNatural .. maxNatural], with a null value for each
-- key that satisfies the given predicate, and a non-null value otherwise.
--
mapWithNullIf :: (Int -> Bool) -> Map Int (Sum Int)
mapWithNullIf hasNullValue = Map.fromList
    [ (k, if hasNullValue k then mempty else Sum 1)
    | k <- [minNatural .. maxNatural]
    ]
