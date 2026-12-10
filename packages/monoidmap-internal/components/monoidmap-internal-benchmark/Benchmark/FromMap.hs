-- |
-- Copyright: © 2022–2026 Jonathan Knowles
-- License: Apache-2.0
--
module Benchmark.FromMap
    ( benchmark
    , fromMapCases
    )
    where

import Benchmark.Common
    ( compareImplementations )
import Data.Bool
    ( Bool (False, True) )
import Data.Eq
    ( Eq ((==)) )
import Data.Function
    ( const, ($) )
import Data.Int
    ( Int )
import Data.Map.Strict
    ( Map )
import Data.Monoid
    ( Monoid (mempty), Sum (Sum) )
import Prelude
    ( even, odd, (^) )
import Test.Tasty.Bench
    ( Benchmark, bgroup )

import qualified Data.Map.Strict as Map
import qualified Data.MonoidMap.Internal.NonNullMap as NonNullMap
import qualified Data.MonoidMap.Internal.NonNullMap.FromMap as FromMap

benchmark :: Benchmark
benchmark =
    bgroup "fromMap" $
    compareImplementations
        ("fromMap", NonNullMap.fromMap)
        fromMapCases
        FromMap.implementations

fromMapCases =
    [ ("no nulls",           om_null_none)
    , ("one null (min key)", om_null_min)
    , ("one null (max key)", om_null_max)
    , ("even nulls",         om_null_even)
    , ("odd nulls",          om_null_odd)
    , ("all nulls",          om_null_all)
    ]

minNatural :: Int
minNatural = 1

-- This value was chosen experimentally. It's high enough to generate maps
-- of a reasonable depth, but low enough for timings to be stable from one
-- run to the next.
--
maxNatural :: Int
maxNatural = 2 ^ (10 :: Int)

-- Maps in which different subsets of keys have 'null' values:
--
om_null_none = mapWithNullIf (const False)   :: Map Int (Sum Int)
om_null_min  = mapWithNullIf (== minNatural) :: Map Int (Sum Int)
om_null_max  = mapWithNullIf (== maxNatural) :: Map Int (Sum Int)
om_null_even = mapWithNullIf even            :: Map Int (Sum Int)
om_null_odd  = mapWithNullIf odd             :: Map Int (Sum Int)
om_null_all  = mapWithNullIf (const True)    :: Map Int (Sum Int)

-- A map from keys [minNatural .. maxNatural], with a null value for each
-- key that satisfies the given predicate, and a non-null value otherwise.
--
mapWithNullIf :: (Int -> Bool) -> Map Int (Sum Int)
mapWithNullIf hasNullValue = Map.fromList
    [ (k, if hasNullValue k then mempty else Sum 1)
    | k <- [minNatural .. maxNatural]
    ]
