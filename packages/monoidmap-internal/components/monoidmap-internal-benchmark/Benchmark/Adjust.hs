-- |
-- Copyright: © 2022–2026 Jonathan Knowles
-- License: Apache-2.0
--
module Benchmark.Adjust
    ( benchmark )
    where

import Benchmark.Common
    ( compareImplementationsWith, withSuffix )
import Control.DeepSeq
    ( NFData, rnf )
import Data.Bool
    ( Bool )
import Data.Function
    ( flip, ($) )
import Data.Int
    ( Int )
import Data.List
    ( concat, filter, foldl', transpose )
import Data.Map.Strict
    ( Map )
import Data.Monoid
    ( Monoid (mempty), Sum (Sum) )
import Data.MonoidMap.Internal.NonNullMap
    ( NonNullMap )
import Prelude
    ( Num ((+), (-)), even, odd, (^) )
import Test.Tasty.Bench
    ( Benchmark, bgroup )

import qualified Data.Map.Strict as Map
import qualified Data.MonoidMap.Internal.NonNullMap as NonNullMap
import qualified Data.MonoidMap.Internal.NonNullMap.Adjust as Adjust

benchmark :: Benchmark
benchmark =
    bgroup "adjust" $
    compareImplementationsWith adjustWith
        ("adjust", NonNullMap.adjust)
        adjustCases
        Adjust.implementations

-- Cases for 'adjust', which together cover every kind of transition that
-- a single call can make, from an old value v0 to a new value v1:
--
-- +----------+----------+-----------+-----------------------------+
-- | Old      | New      | Map       | Detectable?                 |
-- | value    | value    | changed?  |                             |
-- | v0       | v1       |           |                             |
-- +----------+----------+-----------+-----------------------------+
-- |     null |     null | unchanged | yes (with 'null')           |
-- |     null | non-null |   changed | yes (with 'null')           |
-- | non-null |     null |   changed | yes (with 'null')           |
-- | non-null | v1 is v0 | unchanged | yes (with pointer equality) |
-- | non-null | v1 == v0 | unchanged | no  (no `Eq` context)       |
-- | non-null | v1 /= v0 |   changed | no  (no `Eq` context)       |
-- +----------+----------+-----------+-----------------------------+
--
-- In each case, every key is paired with a 'Change', which determines the
-- transition.
--
adjustCases = concat $ transpose
    [ withSuffix " (even)" adjustCasesEven
    , withSuffix " (odd)"  adjustCasesOdd
    ]
  where
    adjustCasesEven = transitions keys_even mm_keys_odd  mm_keys_even
    adjustCasesOdd  = transitions keys_odd  mm_keys_even mm_keys_odd

-- The input that produces each transition in the table above, for the
-- given keys, given:
--
-- m0: a map in which those keys are associated with 'Sum 0'; and
-- m1: a map in which those keys are associated with 'Sum 1':
--
transitions ks m0 m1 =
    [ ("null to null",          (withChange ks Identity, m0))
    , ("null to non-null",      (withChange ks (Add 1) , m0))
    , ("non-null to null",      (withChange ks (Sub 1) , m1))
    , ("non-null to identical", (withChange ks Identity, m1))
    , ("non-null to equal",     (withChange ks (Add 0) , m1))
    , ("non-null to unequal",   (withChange ks (Add 1) , m1))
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

-- Applies the given function to each of the given keys in turn, together
-- with its change, threading the map through each call.
--
adjustAll
    :: ((Int, Change)
        -> NonNullMap Int (Sum Int)
        -> NonNullMap Int (Sum Int))
    -> ([(Int, Change)], NonNullMap Int (Sum Int))
    -> NonNullMap Int (Sum Int)
adjustAll step (kcs, m) = foldl' (flip step) m kcs
{-# NOINLINE adjustAll #-}

-- Adjusts the values associated with all of the given keys in turn, with
-- the given implementation of 'adjust', by making the change that
-- accompanies each key.
--
adjustWith
    :: ((Sum Int -> Sum Int)
        -> Int
        -> NonNullMap Int (Sum Int)
        -> NonNullMap Int (Sum Int))
    -> ([(Int, Change)], NonNullMap Int (Sum Int))
    -> NonNullMap Int (Sum Int)
adjustWith adjust = adjustAll (\(k, c) m -> adjust (change c) k m)
{-# INLINE adjustWith #-}

-- A map from keys [minNatural .. maxNatural], with a null value for each
-- key that satisfies the given predicate, and a non-null value otherwise.
--
mapWithNullIf :: (Int -> Bool) -> Map Int (Sum Int)
mapWithNullIf hasNullValue = Map.fromList
    [ (k, if hasNullValue k then mempty else Sum 1)
    | k <- [minNatural .. maxNatural]
    ]

-- A change to make to a value, with the function passed to 'adjust'.
--
-- The change is chosen for each key separately, and is only known at run time.
-- So the function passed to 'adjust' captures a value that can differ from one
-- call to the next, as in typical use (for example, with `(x :)`). And the
-- compiler can't simplify 'Add 0' to 'Identity': 'Add' always builds a new
-- value.
--
data Change
    = Identity
      -- ^ Returns the value itself.
    | Add Int
      -- ^ Adds to the value.
    | Sub Int
      -- ^ Subtracts from the value.

instance NFData Change where
    rnf Identity = ()
    rnf (Add n)  = rnf n
    rnf (Sub n)  = rnf n

-- Makes the given change to a value.
--
change :: Change -> Sum Int -> Sum Int
change Identity v = v
change (Add n)  v = v + Sum n
change (Sub n)  v = v - Sum n

-- Pairs every one of the given keys with the given change.
--
withChange :: [Int] -> Change -> [(Int, Change)]
withChange ks c = [(k, c) | k <- ks]
