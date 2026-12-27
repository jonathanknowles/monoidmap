{- HLINT ignore "Redundant bracket" -}

-- |
-- Copyright: © 2022–2027 Jonathan Knowles
-- License: Apache-2.0
--
-- Implementations of 'MonoidMap' functions to test.
--
-- Each list starts with a public function at its head, followed by all of its
-- alternative implementations from @monoidmap-internal@, converted to operate
-- on 'MonoidMap' values.
--
-- This module is intended to be imported qualified:
--
-- > import qualified Test.Implementations as Implementations
--
module Test.Implementations
    ( adjust
    , fromList
    , fromMap
    , fromMapWith
    , get
    , mapWithKey
    ) where

import Prelude

import Data.Bifunctor
    ( second )
import Data.Map.Strict
    ( Map )
import Data.Monoid.Null
    ( MonoidNull )
import Data.MonoidMap
    ( MonoidMap )
import Data.MonoidMap.Internal.NonNullMap
    ( NonNullMap )
import Test.Common
    ( Test )

import qualified Data.Monoid.Null as Null
import qualified Data.MonoidMap as MonoidMap
import qualified Data.MonoidMap.Internal.NonNullMap as NonNullMap
import qualified Data.MonoidMap.Internal.NonNullMap.Adjust as Adjust
import qualified Data.MonoidMap.Internal.NonNullMap.FromList as FromList
import qualified Data.MonoidMap.Internal.NonNullMap.FromMap as FromMap
import qualified Data.MonoidMap.Internal.NonNullMap.FromMapWith as FromMapWith
import qualified Data.MonoidMap.Internal.NonNullMap.Get as Get
import qualified Data.MonoidMap.Internal.NonNullMap.MapWithKey as MapWithKey

--------------------------------------------------------------------------------
-- Implementations
--------------------------------------------------------------------------------

adjust
    :: Test k v
    => [(String, (v -> v) -> k -> MonoidMap k v -> MonoidMap k v)]
adjust =
    ( "MonoidMap.adjust"
    , (MonoidMap.adjust)
    )
    : (second convert <$> Adjust.implementations)
  where
    convert f a b m = fromNonNullMap (f a b (toNonNullMap m))

fromList
    :: Test k v => [(String, [(k, v)] -> MonoidMap k v)]
fromList =
    ( "MonoidMap.fromList"
    , (MonoidMap.fromList)
    )
    : (second convert <$> FromList.implementations)
  where
    convert f a = fromNonNullMap (f a)

fromMap
    :: Test k v => [(String, Map k v -> MonoidMap k v)]
fromMap =
    ( "MonoidMap.fromMap"
    , (MonoidMap.fromMap)
    )
    : (second convert <$> FromMap.implementations)
  where
    convert f a = fromNonNullMap (f a)

fromMapWith
    :: Test k v => [(String, (v -> v) -> Map k v -> MonoidMap k v)]
fromMapWith =
    ( "MonoidMap.fromMapWith"
    , (MonoidMap.fromMapWith)
    )
    : (second convert <$> FromMapWith.implementations)
  where
    convert f a b = fromNonNullMap (f a b)

get
    :: Test k v => [(String, k -> MonoidMap k v -> v)]
get =
    ( "MonoidMap.get"
    , (MonoidMap.get)
    )
    : (second convert <$> Get.implementations)
  where
    convert f a m = f a (toNonNullMap m)

mapWithKey
    :: Test k v => [(String, (k -> v -> v) -> MonoidMap k v -> MonoidMap k v)]
mapWithKey =
    ( "MonoidMap.mapWithKey"
    , (MonoidMap.mapWithKey)
    )
    : (second convert <$> MapWithKey.implementations)
  where
    convert f a m = fromNonNullMap (f a (toNonNullMap m))

--------------------------------------------------------------------------------
-- Conversions
--------------------------------------------------------------------------------

-- Rejects maps that contain null values, so that any implementation that
-- produces such a map cannot go unnoticed.
--
fromNonNullMap :: MonoidNull v => NonNullMap k v -> MonoidMap k v
fromNonNullMap m
    | any Null.null o = error "fromNonNullMap: map contains null values"
    | otherwise       = MonoidMap.fromMap o
  where
    o = NonNullMap.toMap m

toNonNullMap :: MonoidNull v => MonoidMap k v -> NonNullMap k v
toNonNullMap = NonNullMap.fromMap . MonoidMap.toMap
