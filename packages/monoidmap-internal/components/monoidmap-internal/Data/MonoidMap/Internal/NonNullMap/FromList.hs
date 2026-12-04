{- HLINT ignore "Redundant bracket" -}
{- HLINT ignore "Use camelCase" -}

-- |
-- Copyright: © 2022–2026 Jonathan Knowles
-- License: Apache-2.0
--
-- Provides alternative implementations of @fromList@.
--
module Data.MonoidMap.Internal.NonNullMap.FromList
    ( implementations
    , fromList_foldl1_fromListWith
    , fromList_foldr1_fromListWith_List
    , fromList_foldr1_fromListWith_Seq
    , fromList_foldr1_insertWith_List
    , fromList_foldr1_insertWith_Seq
    )
    where

import Prelude

import Data.Monoid.Null
    ( MonoidNull )
import Data.MonoidMap.Internal.NonNullMap.FromMap
    ( fromMap_filter_if_any_null )
import Data.MonoidMap.Internal.NonNullMap.Unsafe
    ( NonNullMap )

import qualified Data.List as List
import qualified Data.Map.Strict as Map
import qualified Data.Sequence as Seq

implementations
    :: (Ord k, MonoidNull v)
    => [(String, [(k, v)] -> NonNullMap k v)]
implementations =
    [ ( "fromList_foldl1_fromListWith"
      , (fromList_foldl1_fromListWith)
      )
    , ( "fromList_foldr1_fromListWith_List"
      , (fromList_foldr1_fromListWith_List)
      )
    , ( "fromList_foldr1_fromListWith_Seq"
      , (fromList_foldr1_fromListWith_Seq)
      )
    , ( "fromList_foldr1_insertWith_List"
      , (fromList_foldr1_insertWith_List)
      )
    , ( "fromList_foldr1_insertWith_Seq"
      , (fromList_foldr1_insertWith_Seq)
      )
    ]
{-# INLINE implementations #-}

fromList_foldl1_fromListWith
    :: (Ord k, MonoidNull v) => [(k, v)] -> NonNullMap k v
fromList_foldl1_fromListWith =
    fromMap_filter_if_any_null . Map.fromListWith (flip (<>))
{-# INLINE fromList_foldl1_fromListWith #-}

fromList_foldr1_fromListWith_List
    :: (Ord k, MonoidNull v) => [(k, v)] -> NonNullMap k v
fromList_foldr1_fromListWith_List
    = fromMap_filter_if_any_null
    . Map.map (List.foldl1' (flip (<>)))
    . Map.fromListWith (<>)
    . fmap (fmap (: []))
{-# INLINE fromList_foldr1_fromListWith_List #-}

fromList_foldr1_fromListWith_Seq
    :: (Ord k, MonoidNull v) => [(k, v)] -> NonNullMap k v
fromList_foldr1_fromListWith_Seq
    = fromMap_filter_if_any_null
    . Map.map (foldr1 (<>))
    . Map.fromListWith (flip (<>))
    . fmap (fmap Seq.singleton)
{-# INLINE fromList_foldr1_fromListWith_Seq #-}

fromList_foldr1_insertWith_List
    :: (Ord k, MonoidNull v) => [(k, v)] -> NonNullMap k v
fromList_foldr1_insertWith_List
    = fromMap_filter_if_any_null
    . Map.map (List.foldl1' (flip (<>)))
    . List.foldl'
        (\m (k, v) -> Map.insertWith (++) k [v] m)
        Map.empty
{-# INLINE fromList_foldr1_insertWith_List #-}

fromList_foldr1_insertWith_Seq
    :: (Ord k, MonoidNull v) => [(k, v)] -> NonNullMap k v
fromList_foldr1_insertWith_Seq
    = fromMap_filter_if_any_null
    . Map.map (foldr1 (<>))
    . List.foldl'
        (\m (k, v) -> Map.insertWith (flip (Seq.><)) k (Seq.singleton v) m)
        Map.empty
{-# INLINE fromList_foldr1_insertWith_Seq #-}
