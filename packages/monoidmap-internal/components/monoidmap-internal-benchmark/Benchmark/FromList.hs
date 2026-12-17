-- |
-- Copyright: © 2022–2026 Jonathan Knowles
-- License: Apache-2.0
--
module Benchmark.FromList
    ( benchmark )
    where

import Benchmark.Common
    ( compareImplementations )
import Data.Function
    ( ($) )
import Data.Functor
    ( (<$>) )
import Data.Int
    ( Int )
import Data.List
    ( concatMap, cycle, sortOn, unwords, zip )
import Data.Monoid
    ( Sum (Sum) )
import Data.Semigroup
    ( Semigroup ((<>)) )
import Data.String
    ( String )
import Prelude
    ( Integral (mod), Num ((*), (+), (-)), (^) )
import Text.Show
    ( show )
import Test.Tasty.Bench
    ( Benchmark, bgroup )

import qualified Data.MonoidMap.Internal.NonNullMap as NonNullMap
import qualified Data.MonoidMap.Internal.NonNullMap.FromList as FromList

benchmark :: Benchmark
benchmark =
    bgroup "fromList" $
    concatMap createBenchmarks configurations

-- | Creates benchmarks for the given configuration.
--
-- Benchmarks are created separately for each value type (by pattern matching
-- on @valueType@), so that the compiler knows the concrete value type of each
-- benchmark, and can (in principle) specialise every implementation to that
-- type.
--
createBenchmarks :: Configuration -> [Benchmark]
createBenchmarks
    configuration@Configuration {evaluationMode, valueType, keyOrder, size} =
    case evaluationMode of
        Prebuilt -> createPrebuiltBenchmarks
  where
    -- Creates a benchmark for the public 'fromList' function and then each of
    -- its alternative implementations in turn. Each implementation is applied
    -- to a list that's already fully evaluated, so that the cost of producing
    -- the list itself is excluded. Any difference between implementations can
    -- then (in principle) be attributed to the implementations alone.
    createPrebuiltBenchmarks :: [Benchmark]
    createPrebuiltBenchmarks = case valueType of
        Lists ->
            compareImplementations
                ("fromList", NonNullMap.fromList)
                [(description, keyValuePairs createListValue keyOrder size)]
                FromList.implementations
        Sums ->
            compareImplementations
                ("fromList", NonNullMap.fromList)
                [(description, keyValuePairs createSumValue keyOrder size)]
                FromList.implementations

    description :: String
    description = describeConfiguration configuration

-- | All configurations of the 'fromList' benchmark.
--
configurations :: [Configuration]
configurations =
    [ Configuration {evaluationMode, valueType, keyOrder, size}
    | evaluationMode <-
        [Prebuilt]
    , valueType <-
        [Lists, Sums]
    , keyOrder <-
        [Scrambled]
    , size <-
        [ Size {uniqueKeys = 0016, valuesPerKey = 001}
        , Size {uniqueKeys = 0016, valuesPerKey = 002}
        , Size {uniqueKeys = 0016, valuesPerKey = 004}
        , Size {uniqueKeys = 0016, valuesPerKey = 008}
        , Size {uniqueKeys = 0016, valuesPerKey = 016}
        , Size {uniqueKeys = 0016, valuesPerKey = 032}
        , Size {uniqueKeys = 0016, valuesPerKey = 064}
        , Size {uniqueKeys = 0016, valuesPerKey = 128}
        , Size {uniqueKeys = 0016, valuesPerKey = 256}
        , Size {uniqueKeys = 1024, valuesPerKey = 001}
        , Size {uniqueKeys = 1024, valuesPerKey = 002}
        , Size {uniqueKeys = 1024, valuesPerKey = 004}
        , Size {uniqueKeys = 1024, valuesPerKey = 008}
        , Size {uniqueKeys = 1024, valuesPerKey = 016}
        , Size {uniqueKeys = 1024, valuesPerKey = 032}
        , Size {uniqueKeys = 1024, valuesPerKey = 064}
        ]
    ]

-- | Creates a list value that is never 'mempty'.
createListValue :: Int -> [Int]
createListValue i = [i + 1]

-- | Creates a sum value that is never 'mempty', given a non-negative index.
createSumValue :: Int -> Sum Int
createSumValue i = Sum (i + 1)

-- | Generates a list of key-value pairs, in which:
--
--  - the value of each pair is computed by applying the given function to
--    the index of that pair;
--  - the keys appear in the given order;
--  - the numbers of unique keys and values per key are given by the size.
--
keyValuePairs :: (Int -> v) -> KeyOrder -> Size -> [(Int, v)]
keyValuePairs indexToValue keyOrder Size {uniqueKeys, valuesPerKey} =
    zip (cycle keys) (indexToValue <$> [0 .. valueCount - 1])
  where
    keys = case keyOrder of
        Scrambled -> sortOn scramble [0 .. uniqueKeys - 1]
    scramble key = (key * knuthMultiplier) `mod` (2 ^ (32 :: Int))
    knuthMultiplier = 2_654_435_761
    valueCount = uniqueKeys * valuesPerKey

-- | A configuration of the 'fromList' benchmark.
--
data Configuration = Configuration
    { evaluationMode
        :: !EvaluationMode
    , valueType
        :: !ValueType
    , keyOrder
        :: !KeyOrder
    , size
        :: !Size
    }

-- | How the input for a benchmark is evaluated.
--
data EvaluationMode
    = Prebuilt
      -- ^ Built and fully evaluated before benchmarking starts.

-- | The type of values in a list of key-value pairs.
--
data ValueType
    = Lists
      -- ^ Values of type @[Int]@.
    | Sums
      -- ^ Values of type @Sum Int@.

-- | The order in which keys appear in a list of key-value pairs.
--
data KeyOrder
    = Scrambled
      -- ^ Each key appears once per round, in the same scrambled order in
      --   every round.

-- | The size of a list of key-value pairs.
--
data Size = Size
    { uniqueKeys
        :: !Int
    , valuesPerKey
        :: !Int
    }

describeConfiguration :: Configuration -> String
describeConfiguration Configuration {valueType, size} =
    describeSize size <> describeValueType valueType
  where
    describeSize Size {uniqueKeys, valuesPerKey} = unwords
        [ "(" <>           "keys: " <> show uniqueKeys   <> ")"
        , "(" <> "values per key: " <> show valuesPerKey <> ")"
        ]

    describeValueType = \case
        Lists -> " (lists)"
        Sums  -> " (sums)"
