-- |
-- Copyright: © 2022–2026 Jonathan Knowles
-- License: Apache-2.0
--
module Benchmark.FromList
    ( benchmark )
    where

import Benchmark.Common
    ( compareImplementations, withSuffix )
import Data.Function
    ( ($) )
import Data.Functor
    ( (<$>) )
import Data.Int
    ( Int )
import Data.List
    ( cycle, sortOn, unwords, zip )
import Data.Monoid
    ( Monoid (mconcat), Sum (Sum) )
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
    mconcat
        [ compareImplementations
            ("fromList", NonNullMap.fromList)
            fromListCasesWithLists
            FromList.implementations
        , compareImplementations
            ("fromList", NonNullMap.fromList)
            fromListCasesWithSums
            FromList.implementations
        ]

fromListCases :: (Int -> v) -> [(String, [(Int, v)])]
fromListCases indexToValue =
    [ (caseTitle size, kvs)
    | size <- fromListSizes
    , let kvs = keyValuePairs indexToValue size
    ]
  where
    caseTitle Size {uniqueKeys, valuesPerKey} = unwords
        [ "(" <>           "keys: " <> show uniqueKeys   <> ")"
        , "(" <> "values per key: " <> show valuesPerKey <> ")"
        ]

fromListCasesWithLists =
    withSuffix " (lists)" $ fromListCases createListValue
fromListCasesWithSums =
    withSuffix " (sums)"  $ fromListCases createSumValue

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
--  - the keys repeat in a fixed order, which is a scrambled permutation of
--    @[0 .. uniqueKeys - 1]@;
--  - the numbers of unique keys and values per key are given by the size.
--
keyValuePairs :: (Int -> v) -> Size -> [(Int, v)]
keyValuePairs indexToValue Size {uniqueKeys, valuesPerKey} =
    zip (cycle scrambledKeys) (indexToValue <$> [0 .. valueCount - 1])
  where
    scrambledKeys = sortOn scramble [0 .. uniqueKeys - 1]
    scramble key = (key * knuthMultiplier) `mod` (2 ^ (32 :: Int))
    knuthMultiplier = 2_654_435_761
    valueCount = uniqueKeys * valuesPerKey

fromListSizes :: [Size]
fromListSizes =
    [ Size {uniqueKeys =   16, valuesPerKey =   1}
    , Size {uniqueKeys =   16, valuesPerKey =   2}
    , Size {uniqueKeys =   16, valuesPerKey =   4}
    , Size {uniqueKeys =   16, valuesPerKey =   8}
    , Size {uniqueKeys =   16, valuesPerKey =  16}
    , Size {uniqueKeys =   16, valuesPerKey =  32}
    , Size {uniqueKeys =   16, valuesPerKey =  64}
    , Size {uniqueKeys =   16, valuesPerKey = 128}
    , Size {uniqueKeys =   16, valuesPerKey = 256}
    , Size {uniqueKeys = 1024, valuesPerKey =   1}
    , Size {uniqueKeys = 1024, valuesPerKey =   2}
    , Size {uniqueKeys = 1024, valuesPerKey =   4}
    , Size {uniqueKeys = 1024, valuesPerKey =   8}
    , Size {uniqueKeys = 1024, valuesPerKey =  16}
    , Size {uniqueKeys = 1024, valuesPerKey =  32}
    , Size {uniqueKeys = 1024, valuesPerKey =  64}
    ]

-- | The size of a list of key-value pairs.
--
data Size = Size
    { uniqueKeys
        :: !Int
    , valuesPerKey
        :: !Int
    }
