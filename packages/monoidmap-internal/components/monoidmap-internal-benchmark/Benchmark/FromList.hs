{- HLINT ignore createBenchmarks "Redundant flip" -}
-- |
-- Copyright: © 2022–2026 Jonathan Knowles
-- License: Apache-2.0
--
module Benchmark.FromList
    ( benchmark )
    where

import Benchmark.Common
    ( compareImplementations )
import Benchmark.Permutation
    ( permutation, permute )
import Data.Function
    ( ($), (.), (&), flip )
import Data.List
    ( concatMap, intercalate )
import Data.Monoid
    ( Sum (Sum) )
import Data.Semigroup
    ( Semigroup ((<>)) )
import Data.String
    ( String )
import Data.Word
    ( Word )
import Prelude
    ( Integral (div), Num ((*), (+), (-)) )
import Text.Show
    ( show )
import Test.Tasty.Bench
    ( Benchmark, bench, bgroup, nf )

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
        Streamed -> createStreamedBenchmark & (: [])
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

    -- Creates a single benchmark that applies the public 'fromList' function
    -- to an unevaluated list. Here, the compiler can (in principle) fuse the
    -- code that produces the list with the code that consumes it, so that the
    -- list never needs to be built. If a change to 'fromList' were to prevent
    -- that fusion, this benchmark would (hopefully) reflect that.
    createStreamedBenchmark :: Benchmark
    createStreamedBenchmark = case valueType of
        Lists ->
            bench description $ flip nf size
                (NonNullMap.fromList . keyValuePairs createListValue keyOrder)
        Sums ->
            bench description $ flip nf size
                (NonNullMap.fromList . keyValuePairs createSumValue keyOrder)

    description :: String
    description = describeConfiguration configuration

-- | All configurations of the 'fromList' benchmark.
--
configurations :: [Configuration]
configurations =
    [ Configuration {evaluationMode, valueType, keyOrder, size}
    | evaluationMode <-
        [Prebuilt, Streamed]
    , valueType <-
        [Lists, Sums]
    , keyOrder <-
        [Ascending, Scrambled]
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
createListValue :: Word -> [Word]
createListValue i = [i]

-- | Creates a sum value that is never 'mempty'.
createSumValue :: Word -> Sum Word
createSumValue i = Sum (i + 1)

-- | Generates a list of key-value pairs, in which:
--
--  - the value of each pair is computed by applying the given function to
--    the index of that pair;
--  - the keys appear in the given order;
--  - the numbers of unique keys and values per key are given by the size.
--
-- The @INLINE@ pragma makes this definition available at each use, so that
-- the compiler can (in principle) fuse the list it produces with the code
-- that consumes it.
--
keyValuePairs :: (Word -> v) -> KeyOrder -> Size -> [(Word, v)]
keyValuePairs indexToValue keyOrder Size {uniqueKeys, valuesPerKey} =
    [(indexToKey i, indexToValue i) | i <- [0 .. valueCount - 1]]
  where
    indexToKey = case keyOrder of
        Ascending -> (`div` valuesPerKey)
        Scrambled -> permute keyPermutation
    keyPermutation = permutation uniqueKeys
    valueCount = uniqueKeys * valuesPerKey
{-# INLINE keyValuePairs #-}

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
    | Streamed
      -- ^ Produced lazily during benchmarking, so that the code that produces
      --   it can be fused with the code that consumes it.

-- | The type of values in a list of key-value pairs.
--
data ValueType
    = Lists
      -- ^ Values of type @[Word]@.
    | Sums
      -- ^ Values of type @Sum Word@.

-- | The order in which keys appear in a list of key-value pairs.
--
data KeyOrder
    = Ascending
      -- ^ Keys appear in ascending order, with all the values for each key
      --   adjacent to one another. This order is common in practice (for
      --   example, when a list comes from another map).
    | Scrambled
      -- ^ Each key appears once per round, in the same scrambled order in
      --   every round.

-- | The size of a list of key-value pairs.
--
data Size = Size
    { uniqueKeys
        :: !Word
    , valuesPerKey
        :: !Word
    }

describeConfiguration :: Configuration -> String
describeConfiguration
    Configuration {evaluationMode, valueType, keyOrder, size} =
    intercalate ", "
        [ describeEvaluationMode evaluationMode
        , describeValueType valueType
        , describeKeyOrder keyOrder
        , describeSize size
        ]
  where
    describeEvaluationMode = \case
        Prebuilt -> "prebuilt"
        Streamed -> "streamed"

    describeValueType = \case
        Lists -> "lists"
        Sums  -> "sums"

    describeKeyOrder = \case
        Ascending -> "ascending keys"
        Scrambled -> "scrambled keys"

    describeSize Size {uniqueKeys, valuesPerKey} =
        intercalate ", "
            [ "unique keys: " <> show uniqueKeys
            , "values per key: " <> show valuesPerKey
            ]
