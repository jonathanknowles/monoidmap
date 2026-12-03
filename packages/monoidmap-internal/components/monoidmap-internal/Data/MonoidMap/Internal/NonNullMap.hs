{-# LANGUAGE CPP #-}

-- |
-- Copyright: © 2022–2026 Jonathan Knowles
-- License: Apache-2.0
--
-- Provides the 'NonNullMap' type and related functions.
--
-- This module is intended to be imported qualified:
--
-- @
-- import Data.MonoidMap.Internal.NonNullMap (NonNullMap (..))
-- import Data.MonoidMap.Internal.NonNullMap qualified as NonNullMap
-- @
--
module Data.MonoidMap.Internal.NonNullMap
    (
    -- * Type
      NonNullMap (..)

    -- * Construction
    , fromList
    , fromListOfLists
    , fromMap
    , fromMapWith

    -- * Deconstruction
    , toMap

    -- * Lookup
    , get

    -- * Modification
    , adjust
    )
    where

import Prelude hiding
    ( null )

import Data.Map.Strict
    ( Map )
import Data.Monoid.Null
    ( MonoidNull (null) )
import Data.MonoidMap.Internal.NonNull
    ( NonNull )
import Data.MonoidMap.Internal.NonNullMap.Adjust
    ( adjust_alter )
import Data.MonoidMap.Internal.NonNullMap.FromList
    ( fromList_foldl1_fromListWith
#if MIN_VERSION_containers(0,8,0)
    , fromList_foldr1_fromListWith_List
#else
    , fromList_foldr1_insertWith_Seq
#endif
    )
import Data.MonoidMap.Internal.NonNullMap.FromMap
    ( fromMap_filter_if_any_null )
import Data.MonoidMap.Internal.NonNullMap.FromMapWith
    ( fromMapWith_mapMaybe )
import Data.MonoidMap.Internal.NonNullMap.Get
    ( get_lookup )
import Data.MonoidMap.Internal.NonNullMap.Unsafe
    ( NonNullMap (..), toMap )

--------------------------------------------------------------------------------
-- Construction
--------------------------------------------------------------------------------

-- | Constructs a 'NonNullMap' from a list of key-value pairs, combining the
--   values for each key with '(<>)' in the order that they appear, and
--   removing all 'null' values.
--
-- This function selects which of the implementations in
-- "Data.MonoidMap.Internal.NonNullMap.FromList" is used by the public
-- @fromList@ function of the @monoidmap@ package.
--
fromList :: (Ord k, MonoidNull v) => [(k, v)] -> NonNullMap k v
fromList = fromList_foldl1_fromListWith
{-# INLINE [1] fromList #-}

{-# RULES
"NonNullMap.fromList/List"
    fromList = fromListOfLists :: Ord k => [(k, [v])] -> NonNullMap k [v]
#-}

-- | An implementation of 'fromList' optimised for list values.
--
fromListOfLists :: Ord k => [(k, [v])] -> NonNullMap k [v]
--
-- In version `0.8` of `containers`, `Map.fromListWith` was rewritten to use
-- `MapBuilder`. With version `0.8` and later, benchmarks have consistently
-- shown that constructing a map with `Map.fromListWith` is generally faster
-- than constructing it with repeated calls to `Map.insertWith`.
--
#if MIN_VERSION_containers(0,8,0)
fromListOfLists = fromList_foldr1_fromListWith_List
#else
fromListOfLists = fromList_foldr1_insertWith_Seq
#endif
{-# INLINE fromListOfLists #-}

-- | Constructs a 'NonNullMap' from an ordinary 'Map', removing all
--   'null' values.
--
-- This function selects which of the implementations in
-- "Data.MonoidMap.Internal.NonNullMap.FromMap" is used by the public @fromMap@
-- function of the @monoidmap@ package.
--
fromMap :: MonoidNull v => Map k v -> NonNullMap k v
fromMap = fromMap_filter_if_any_null
{-# INLINE fromMap #-}

-- | Constructs a 'NonNullMap' from an ordinary 'Map', applying the given
--   function to all values, and removing all 'null' values.
--
-- This function selects which of the implementations in
-- "Data.MonoidMap.Internal.NonNullMap.FromMapWith" is used by the public
-- @fromMapWith@ function of the @monoidmap@ package.
--
fromMapWith :: MonoidNull v2 => (v1 -> v2) -> Map k v1 -> NonNullMap k v2
fromMapWith = fromMapWith_mapMaybe
{-# INLINE fromMapWith #-}

--------------------------------------------------------------------------------
-- Lookup
--------------------------------------------------------------------------------

-- | Gets the value associated with the given key, returning 'mempty' if the
--   key is not present.
--
-- This function selects which of the implementations in
-- "Data.MonoidMap.Internal.NonNullMap.Get" is used by the public @get@
-- function of the @monoidmap@ package.
--
get :: (Ord k, Monoid v) => k -> NonNullMap k v -> v
get = get_lookup
{-# INLINE get #-}

--------------------------------------------------------------------------------
-- Modification
--------------------------------------------------------------------------------

-- | Applies the given function to the value associated with the given key (or
--   to 'mempty' if the key is not present), removing the key if the result is
--   'null'.
--
-- This function selects which of the implementations in
-- "Data.MonoidMap.Internal.NonNullMap.Adjust" is used by the public @adjust@
-- function of the @monoidmap@ package.
--
adjust
    :: (Ord k, MonoidNull v)
    => (v -> v)
    -> k
    -> NonNullMap k v
    -> NonNullMap k v
adjust = adjust_alter
{-# INLINE adjust #-}
