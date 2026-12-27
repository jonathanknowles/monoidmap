-- |
-- Copyright: © 2022–2027 Jonathan Knowles
-- License: Apache-2.0
--
module Benchmark.MapWithKey
    ( benchmark )
    where

import Benchmark.Common
    ( compareImplementationsWith )
import Data.Bool
    ( Bool (False, True) )
import Data.Eq
    ( Eq ((==)) )
import Data.Function
    ( const, ($) )
import Data.Int
    ( Int )
import Data.Monoid
    ( Monoid (mempty), Sum (Sum) )
import Data.MonoidMap.Internal.NonNullMap
    ( NonNullMap )
import Data.Tuple
    ( uncurry )
import Prelude
    ( even, odd, (^) )
import Test.Tasty.Bench
    ( Benchmark, bgroup )

import qualified Data.Map.Strict as Map
import qualified Data.MonoidMap.Internal.NonNullMap as NonNullMap
import qualified Data.MonoidMap.Internal.NonNullMap.MapWithKey as MapWithKey

benchmark :: Benchmark
benchmark =
    bgroup "mapWithKey" $
    compareImplementationsWith uncurry
        ("mapWithKey", NonNullMap.mapWithKey)
        mapWithKeyCases
        MapWithKey.implementations

-- Each case starts with the same map, but nullifies values for a different set
-- of keys.
--
mapWithKeyCases =
    [ ("no nulls",           (nullifyIf (const False)  , inputMap))
    , ("one null (min key)", (nullifyIf (== minNatural), inputMap))
    , ("one null (max key)", (nullifyIf (== maxNatural), inputMap))
    , ("even nulls",         (nullifyIf even           , inputMap))
    , ("odd nulls",          (nullifyIf odd            , inputMap))
    , ("all nulls",          (nullifyIf (const True)   , inputMap))
    ]

minNatural :: Int
minNatural = 1

-- This value was chosen experimentally. It's high enough to generate maps
-- of a reasonable depth, but low enough for timings to be stable from one
-- run to the next.
--
maxNatural :: Int
maxNatural = 2 ^ (10 :: Int)

inputMap :: NonNullMap Int (Sum Int)
inputMap = NonNullMap.fromMap $ Map.fromList
    [ (k, Sum 1)
    | k <- [minNatural .. maxNatural]
    ]

nullifyIf :: (Int -> Bool) -> Int -> Sum Int -> Sum Int
nullifyIf condition k v = if condition k then mempty else v
