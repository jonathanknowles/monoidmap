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
    ( fmap, (<$>) )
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
    ( Integral (mod), Num ((*), (-)), (^) )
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

fromListCases =
    [ (caseTitle keyCount valuesPerKey, kvs)
    | (keyCount, valuesPerKey) <-
        [ (  16,   1)
        , (  16,   2)
        , (  16,   4)
        , (  16,   8)
        , (  16,  16)
        , (  16,  32)
        , (  16,  64)
        , (  16, 128)
        , (  16, 256)
        , (1024,   1)
        , (1024,   2)
        , (1024,   4)
        , (1024,   8)
        , (1024,  16)
        , (1024,  32)
        , (1024,  64)
        ]
    , let kvs = keyValuePairs keyCount (keyCount * valuesPerKey)
    ]
  where
    caseTitle keyCount valuesPerKey = unwords
        [ "(" <>           "keys: " <> show     keyCount <> ")"
        , "(" <> "values per key: " <> show valuesPerKey <> ")"
        ]

fromListCasesWithLists =
    withSuffix " (lists)" $ withValues (: []) fromListCases
fromListCasesWithSums =
    withSuffix " (sums)"  $ withValues Sum    fromListCases

-- A list of key-value pairs, in which the values [1 .. valueCount] are
-- spread evenly across the given number of unique keys.
--
-- The keys repeat in a fixed order, which is a scrambled permutation of
-- [0 .. uniqueKeyCount - 1].
--
keyValuePairs :: Int -> Int -> [(Int, Int)]
keyValuePairs uniqueKeyCount valueCount =
    zip (cycle scrambledKeys) [1 .. valueCount]
  where
    scrambledKeys = sortOn scramble [0 .. uniqueKeyCount - 1]
    scramble key = (key * knuthMultiplier) `mod` (2 ^ (32 :: Int))
    knuthMultiplier = 2_654_435_761

-- Applies the given function to every value of every case.
--
withValues :: (v1 -> v2) -> [(String, [(k, v1)])] -> [(String, [(k, v2)])]
withValues f cases = [(label, fmap f <$> kvs) | (label, kvs) <- cases]
