-- |
-- Copyright: © 2022–2026 Jonathan Knowles
-- License: Apache-2.0
--
module Benchmark.FromList
    ( benchmark )
    where

import Benchmark.Common
    ( compareImplementations )
import Control.DeepSeq
    ( NFData (rnf), rwhnf )
import Data.Function
    ( ($), (.) )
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
    ( Integral (div, mod), Num ((*), (+), (-)), seq, (^) )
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
        -- With streamed input, we only benchmark the public function, to see
        -- whether or not the code that produces its input is fused with the
        -- code that consumes it.
        , compareImplementations
            ("fromList", NonNullMap.fromList . streamedKeyValuePairs)
            (streamedCases (: []))
            []
        , compareImplementations
            ("fromList", NonNullMap.fromList . streamedKeyValuePairs)
            (streamedCases Sum)
            []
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

knuthMultiplier :: Int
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

-- Cases for 'fromList' with streamed input, with values computed by the
-- given function.
--
streamedCases
    :: forall v. Typeable v
    => (Int -> v)
    -> [(String, StreamedInput v)]
streamedCases fromInt =
    [ ( fromListLabel Streamed (typeRep (Proxy @v)) keyOrder size
      , StreamedInput fromInt keyOrder size
      )
    | keyOrder <- [Ascending, Scrambled]
    , size <- fromListSizes
    ]

-- Like 'prebuiltKeyValuePairs', but produces key-value pairs lazily, so
-- that the code that produces them can be fused with the code that
-- consumes them.
--
-- With scrambled keys, the keys repeat in a scrambled order (given that
-- the number of unique keys is a power of two), although not the same
-- scrambled order as that used by 'keyValuePairs'.
--
streamedKeyValuePairs :: StreamedInput v -> [(Int, v)]
streamedKeyValuePairs (StreamedInput fromInt keyOrder size) =
    [ (key i, fromInt (i + 1))
    | i <- [0 .. uniqueKeys size * valuesPerKey size - 1]
    ]
  where
    key i = case keyOrder of
        Ascending -> i `div` valuesPerKey size
        Scrambled -> (i * knuthMultiplier) `mod` uniqueKeys size
{-# INLINE streamedKeyValuePairs #-}

-- | How the input for a benchmark is produced.
--
data Input
    = Prebuilt
      -- ^ Built and fully evaluated before benchmarking starts.
    | Streamed
      -- ^ Produced lazily during benchmarking, so that the code that produces
      --   it can be fused with the code that consumes it.

inputLabel :: Input -> String
inputLabel Prebuilt = "prebuilt"
inputLabel Streamed = "streamed"

-- | The order in which keys appear in a list of key-value pairs.
--
data KeyOrder
    = Ascending
      -- ^ Keys appear in ascending order.
    | Scrambled
      -- ^ Keys appear in a scrambled order.

instance NFData KeyOrder where
    rnf Ascending = ()
    rnf Scrambled = ()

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

instance NFData Size where
    rnf (Size u v) = rnf (u, v)

-- | The input for a benchmark case with streamed input.
--
data StreamedInput v = StreamedInput (Int -> v) KeyOrder Size

instance NFData (StreamedInput v) where
    rnf (StreamedInput f k s) = rwhnf f `seq` rnf (k, s)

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
