-- |
-- Copyright: © 2022–2026 Jonathan Knowles
-- License: Apache-2.0
--
module Benchmark.FromMapWith
    ( benchmark )
    where

import Benchmark.Common
    ( compareImplementationsWith )
import Benchmark.FromMap
    ( fromMapCases )
import Data.Function
    ( ($) )
import Data.Semigroup
    ( Semigroup ((<>)) )
import Test.Tasty.Bench
    ( Benchmark, bgroup )

import qualified Data.MonoidMap.Internal.NonNullMap as NonNullMap
import qualified Data.MonoidMap.Internal.NonNullMap.FromMapWith as FromMapWith

benchmark :: Benchmark
benchmark =
    bgroup "fromMapWith" $
    compareImplementationsWith (\f -> f double)
        ("fromMapWith", NonNullMap.fromMapWith)
        fromMapCases
        FromMapWith.implementations

-- A simple function that replaces every value with a new value, while:
--
--  - preserving existing null values; and
--  - not introducing any new null values.
--
double :: Semigroup m => m -> m
double m = m <> m
