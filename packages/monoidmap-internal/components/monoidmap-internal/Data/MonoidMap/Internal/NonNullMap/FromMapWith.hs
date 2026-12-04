{- HLINT ignore "Redundant bracket" -}
{- HLINT ignore "Use camelCase" -}

-- |
-- Copyright: © 2022–2026 Jonathan Knowles
-- License: Apache-2.0
--
-- Provides alternative implementations of @fromMapWith@, which constructs a
-- map of 'NonNull' values from an ordinary map, applying a function to all
-- values.
--
-- These implementations are exported so that they can be benchmarked against
-- one another.
--
module Data.MonoidMap.Internal.NonNullMap.FromMapWith
    ( implementations
    , fromMapWith_mapMaybe
    , fromMapWith_map_filter
    , fromMapWith_map_filter_if_any_null
    )
    where

import Prelude

import Data.Map.Strict
    ( Map )
import Data.Monoid.Null
    ( MonoidNull )
import Data.MonoidMap.Internal.NonNull
    ( NonNull, nonNull )
import Data.MonoidMap.Internal.NonNullMap.FromMap
    ( fromMap_filter
    , fromMap_filter_if_any_null
    )
import Data.MonoidMap.Internal.NonNullMap.Unsafe
    ( NonNullMap (..) )

import qualified Data.Map.Strict as Map

implementations
    :: MonoidNull v2
    => [(String, (v1 -> v2) -> Map k v1 -> NonNullMap k v2)]
implementations =
    [ ( "fromMapWith_mapMaybe"
      , (fromMapWith_mapMaybe)
      )
    , ( "fromMapWith_map_filter"
      , (fromMapWith_map_filter)
      )
    , ( "fromMapWith_map_filter_if_any_null"
      , (fromMapWith_map_filter_if_any_null)
      )
    ]
{-# INLINE implementations #-}

fromMapWith_mapMaybe
    :: MonoidNull v2 => (v1 -> v2) -> Map k v1 -> NonNullMap k v2
fromMapWith_mapMaybe f = NonNullMap . Map.mapMaybe (nonNull . f)
{-# INLINE fromMapWith_mapMaybe #-}

fromMapWith_map_filter
    :: MonoidNull v2 => (v1 -> v2) -> Map k v1 -> NonNullMap k v2
fromMapWith_map_filter f = fromMap_filter . Map.map f
{-# INLINE fromMapWith_map_filter #-}

fromMapWith_map_filter_if_any_null
    :: MonoidNull v2 => (v1 -> v2) -> Map k v1 -> NonNullMap k v2
fromMapWith_map_filter_if_any_null f = fromMap_filter_if_any_null . Map.map f
{-# INLINE fromMapWith_map_filter_if_any_null #-}
