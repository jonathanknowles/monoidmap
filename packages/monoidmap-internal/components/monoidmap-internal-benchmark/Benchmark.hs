-- |
-- Copyright: © 2022–2027 Jonathan Knowles
-- License: Apache-2.0
--
-- Benchmark for internal implementations of 'MonoidMap' functions.
--
-- When a 'MonoidMap' function has alternative internal implementations (such
-- as the 'fromMap' function), we benchmark each alternative implementation
-- against the public function.
--
-- Each list of alternative implementations is marked with `INLINE`, so that
-- every implementation is specialised to the key and value types of the cases
-- with which it is benchmarked.
--
module Benchmark
    ( main )
    where

import System.IO
    ( IO )
import Test.Tasty.Bench
    ( defaultMain )

import qualified Benchmark.Adjust as Adjust
import qualified Benchmark.FromList as FromList
import qualified Benchmark.FromMap as FromMap
import qualified Benchmark.FromMapWith as FromMapWith
import qualified Benchmark.Get as Get
import qualified Benchmark.MapWithKey as MapWithKey
import qualified Benchmark.Permutation as Permutation

main :: IO ()
main = defaultMain
    [ Adjust.benchmark
    , FromList.benchmark
    , FromMap.benchmark
    , FromMapWith.benchmark
    , Get.benchmark
    , MapWithKey.benchmark
    , Permutation.spec
    ]
