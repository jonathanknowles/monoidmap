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
    ( fmap, (<$>) )
import Data.Int
    ( Int )
import Data.List
    ( cycle, intercalate, sortOn, zip )
import Data.Monoid
    ( Monoid (mconcat), Sum (Sum) )
import Data.Proxy
    ( Proxy (Proxy) )
import Data.Semigroup
    ( Semigroup ((<>)) )
import Data.String
    ( String )
import Data.Tuple
    ( fst )
import Data.Typeable
    ( TypeRep, Typeable, typeRep )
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
            (prebuiltCases (: []))
            FromList.implementations
        , compareImplementations
            ("fromList", NonNullMap.fromList)
            (prebuiltCases Sum)
            FromList.implementations
        ]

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

-- Cases for 'fromList' with prebuilt input, with values computed by the
-- given function.
--
prebuiltCases :: forall v. Typeable v => (Int -> v) -> [(String, [(Int, v)])]
prebuiltCases fromInt =
    [ ( fromListLabel Prebuilt (typeRep (Proxy @v)) keyOrder size
      , fmap fromInt <$> prebuiltKeyValuePairs keyOrder size
      )
    | keyOrder <- [Ascending, Scrambled]
    , size <- fromListSizes
    ]

prebuiltKeyValuePairs :: KeyOrder -> Size -> [(Int, Int)]
prebuiltKeyValuePairs keyOrder size =
    case keyOrder of
        Ascending -> sortOn fst kvs
        Scrambled ->            kvs
  where
    kvs = keyValuePairs
        (uniqueKeys size) (uniqueKeys size * valuesPerKey size)

-- | How the input for a benchmark is produced.
--
data Input
    = Prebuilt
      -- ^ Built and fully evaluated before benchmarking starts.

inputLabel :: Input -> String
inputLabel Prebuilt = "prebuilt"

-- | The order in which keys appear in a list of key-value pairs.
--
data KeyOrder
    = Ascending
      -- ^ Keys appear in ascending order.
    | Scrambled
      -- ^ Keys appear in a scrambled order.

keyOrderLabel :: KeyOrder -> String
keyOrderLabel Ascending = "ascending keys"
keyOrderLabel Scrambled = "scrambled keys"

-- | The size of a list of key-value pairs.
--
data Size = Size
    { uniqueKeys
        :: !Int
    , valuesPerKey
        :: !Int
    }

-- | Labels a benchmark case for 'fromList'.
--
fromListLabel :: Input -> TypeRep -> KeyOrder -> Size -> String
fromListLabel input valueType keyOrder size = intercalate ", "
    [ inputLabel input
    , "values: " <> show valueType
    , keyOrderLabel keyOrder
    , "unique keys: " <> show (uniqueKeys size)
    , "values per key: " <> show (valuesPerKey size)
    ]
