-- |
-- Copyright: © 2022–2026 Jonathan Knowles
-- License: Apache-2.0
--
-- Definitions shared by the benchmarks of more than one function.
--
module Benchmark.Common
    ( compareImplementations
    , compareImplementationsWith
    , withSuffix
    )
    where

import Control.DeepSeq
    ( NFData, rnf )
import Control.Exception
    ( evaluate )
import Data.Bifunctor
    ( second )
import Data.Function
    ( ($) )
import Data.Functor
    ( (<$>) )
import Data.Semigroup
    ( Semigroup ((<>)) )
import Data.String
    ( String )
import Test.Tasty.Bench
    ( Benchmark, bcompare, bench, bgroup, env, nf )

-- | Compares implementations of a public function with the public function
--   itself, for each of the given cases.
--
-- For each case, the time taken by each implementation is reported relative
-- to the time taken by the public function.
--
-- The input for each case is fully evaluated before any of its benchmarks
-- run.
--
compareImplementations
    :: (NFData i, NFData r)
    => (String, i -> r)
    -- ^ The public function, with its name.
    -> [(String, i)]
    -- ^ Cases (inputs) to benchmark, each with a label.
    -> [(String, i -> r)]
    -- ^ Implementations of the public function, each with a name.
    -> [Benchmark]
compareImplementations (publicName, public) cases implementations =
    [ withFullyEvaluated input $
      bgroup label $
        bench publicName (nf public input) :
        [ bcompare (relativeToPublic label) $ bench name $ nf f input
        | (name, f) <- implementations
        ]
    | (label, input) <- cases
    ]
  where
    -- Matches the benchmark of the public function for the given case (and
    -- nothing else):
    relativeToPublic label =
        "$NF == \"" <> publicName <> "\""
        <> " && $(NF-1) == \"" <> label <> "\""

-- | Like 'compareImplementations', but first applies the given function to
--   the public function and to every implementation.
--
compareImplementationsWith
    :: (NFData i, NFData r)
    => (f -> i -> r)
    -> (String, f)
    -> [(String, i)]
    -> [(String, f)]
    -> [Benchmark]
compareImplementationsWith prepare public cases implementations =
    compareImplementations
        (second prepare public) cases (second prepare <$> implementations)

-- | Fully evaluates the given value before running the given benchmark, so
--   that no measurement includes the time taken to evaluate it.
--
withFullyEvaluated :: NFData a => a -> Benchmark -> Benchmark
withFullyEvaluated a benchmark = env (evaluate (rnf a)) (\_ -> benchmark)

-- | Appends the given suffix to the label of each case.
--
withSuffix :: String -> [(String, i)] -> [(String, i)]
withSuffix s cases = [(label <> s, input) | (label, input) <- cases]
