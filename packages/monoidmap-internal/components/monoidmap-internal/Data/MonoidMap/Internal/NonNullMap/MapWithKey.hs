{- HLINT ignore "Redundant bracket" -}
{- HLINT ignore "Use camelCase" -}

-- |
-- Copyright: © 2022–2027 Jonathan Knowles
-- License: Apache-2.0
--
-- Provides alternative implementations of @mapWithKey@.
--
module Data.MonoidMap.Internal.NonNullMap.MapWithKey
    ( implementations
    , mapWithKey_mapMaybeWithKey
    , mapWithKey_mapWithKey_filter_if_any_null
    , mapWithKey_traverseMaybeWithKey
    )
    where

import Prelude

import Data.Functor.Identity
    ( Identity (..) )
import Data.Monoid.Null
    ( MonoidNull )
import Data.MonoidMap.Internal.NonNullMap.FromMap
    ( fromMap_filter_if_any_null )
import Data.MonoidMap.Internal.NonNullMap.Unsafe
    ( NonNullMap (..), toMap )

import qualified Data.Map.Strict as Map
import qualified Data.MonoidMap.Internal.NonNull as NonNull

implementations
    :: MonoidNull v2
    => [(String, (k -> v1 -> v2) -> NonNullMap k v1 -> NonNullMap k v2)]
implementations =
    [ ( "mapWithKey_mapMaybeWithKey"
      , (mapWithKey_mapMaybeWithKey)
      )
    , ( "mapWithKey_mapWithKey_filter_if_any_null"
      , (mapWithKey_mapWithKey_filter_if_any_null)
      )
    , ( "mapWithKey_traverseMaybeWithKey"
      , (mapWithKey_traverseMaybeWithKey)
      )
    ]
{-# INLINE implementations #-}

mapWithKey_mapMaybeWithKey
    :: MonoidNull v2
    => (k -> v1 -> v2)
    -> NonNullMap k v1
    -> NonNullMap k v2
mapWithKey_mapMaybeWithKey f (NonNullMap m) = NonNullMap $
    Map.mapMaybeWithKey (\k v -> NonNull.nonNull $ NonNull.apply (f k) v) m
{-# INLINE mapWithKey_mapMaybeWithKey #-}

mapWithKey_mapWithKey_filter_if_any_null
    :: MonoidNull v2
    => (k -> v1 -> v2)
    -> NonNullMap k v1
    -> NonNullMap k v2
mapWithKey_mapWithKey_filter_if_any_null f =
    fromMap_filter_if_any_null . Map.mapWithKey f . toMap
{-# INLINE mapWithKey_mapWithKey_filter_if_any_null #-}

mapWithKey_traverseMaybeWithKey
    :: MonoidNull v2
    => (k -> v1 -> v2)
    -> NonNullMap k v1
    -> NonNullMap k v2
mapWithKey_traverseMaybeWithKey f (NonNullMap m) =
    NonNullMap . runIdentity $
    Map.traverseMaybeWithKey
        (\k v -> Identity $ NonNull.nonNull $ NonNull.apply (f k) v) m
{-# INLINE mapWithKey_traverseMaybeWithKey #-}
