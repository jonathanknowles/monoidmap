{-# LANGUAGE AllowAmbiguousTypes #-}

{- HLINT ignore "Redundant bracket" -}
{- HLINT ignore "Use camelCase" -}
{- HLINT ignore "Use null" -}

-- |
-- Copyright: © 2022–2026 Jonathan Knowles
-- License: Apache-2.0
--
module Data.MonoidMap.ConversionSpec
    ( spec
    ) where

import Prelude

import Control.Monad
    ( forM_ )
import Data.Function
    ( (&) )
import Data.Map.Strict
    ( Map )
import Data.MonoidMap
    ( MonoidMap, nonNullCount )
import Data.Proxy
    ( Proxy (..) )
import Data.Set
    ( Set )
import Test.Common
    ( Key
    , Test
    , TestValueType (TestValueType)
    , describeAll
    , makeSpec
    , property
    , testValueTypesAll
    )
import Test.Hspec
    ( Spec, describe, it )
import Test.QuickCheck
    ( Fun (..), Property, applyFun, applyFun2, cover, (===) )

import qualified Data.Foldable as F
import qualified Data.List as List
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as Map
import qualified Data.Monoid.Null as Null
import qualified Data.MonoidMap as MonoidMap
import qualified Data.Set as Set
import qualified Test.Implementations as Implementations

spec :: Spec
spec = describe "Conversions" $ do

    forM_ testValueTypesAll $
        \(TestValueType p) -> specFor (Proxy @Key) p

specFor :: forall k v. Test k v => Proxy k -> Proxy v -> Spec
specFor = makeSpec $ do

    describe "fromList" $
        describeAll Implementations.fromList $ \fromList -> do
            it "prop_fromList_get" $
                prop_fromList_get
                    @k @v fromList & property
            it "prop_fromList_get_mconcat" $
                prop_fromList_get_mconcat
                    @k @v fromList & property
            it "prop_fromList_mempty" $
                prop_fromList_mempty
                    @k @v fromList & property
            it "prop_fromList_mappend" $
                prop_fromList_mappend
                    @k @v fromList & property
            it "prop_fromList_singleton" $
                prop_fromList_singleton
                    @k @v fromList & property
            it "prop_fromList_foldMap_singleton" $
                prop_fromList_foldMap_singleton
                    @k @v fromList & property
            it "prop_fromList_toMap" $
                prop_fromList_toMap
                    @k @v fromList & property
            it "prop_fromList_toList" $
                prop_fromList_toList
                    @k @v fromList & property
            it "prop_toList_fromList" $
                prop_toList_fromList
                    @k @v fromList & property

    describe "fromListWith" $ do
        it "prop_fromListWith_get" $
            prop_fromListWith_get
                @k @v & property
        it "prop_fromListWith_get_foldl1" $
            prop_fromListWith_get_foldl1
                @k @v & property
        it "prop_fromListWith_mappend_fromList" $
            prop_fromListWith_mappend_fromList
                @k @v & property

    describe "toList" $ do
        it "prop_toList_sort" $
            prop_toList_sort
                @k @v & property

    describe "fromMap" $
        describeAll Implementations.fromMap $ \fromMap -> do
            it "prop_fromMap_get" $
                prop_fromMap_get
                    @k @v fromMap & property
            it "prop_fromMap_toMap" $
                prop_fromMap_toMap
                    @k @v fromMap & property
            it "prop_toMap_fromMap" $
                prop_toMap_fromMap
                    @k @v fromMap & property

    describe "fromMapWith" $
        describeAll Implementations.fromMapWith $ \fromMapWith -> do
            it "prop_fromMapWith_fromMap" $
                prop_fromMapWith_fromMap
                    @k @v fromMapWith & property
            it "prop_fromMapWith_get" $
                prop_fromMapWith_get
                    @k @v fromMapWith & property
            it "prop_fromMapWith_toMap" $
                prop_fromMapWith_toMap
                    @k @v fromMapWith & property

    describe "fromSet" $ do
        it "prop_fromSet_get" $
            prop_fromSet_get
                @k @v & property

--------------------------------------------------------------------------------
-- Conversion to and from lists
--------------------------------------------------------------------------------

prop_fromList_get
    :: Test k v => ([(k, v)] -> MonoidMap k v) -> [(k, v)] -> k -> Property
prop_fromList_get fromList kvs k =
    MonoidMap.get k (fromList kvs)
        ===
        F.foldMap snd (filter ((== k) . fst) kvs)
    & cover 2
        (matchingKeyCount == 0)
        "matchingKeyCount == 0"
    & cover 2
        (matchingKeyCount == 1)
        "matchingKeyCount == 1"
    & cover 2
        (matchingKeyCount == 2)
        "matchingKeyCount == 2"
    & cover 2
        (matchingKeyCount >= 3)
        "matchingKeyCount >= 3"
  where
    matchingKeyCount =
        length $ filter ((== k) . fst) kvs

prop_fromList_get_mconcat
    :: Test k v => ([(k, v)] -> MonoidMap k v) -> [(k, v)] -> k -> Property
prop_fromList_get_mconcat fromList kvs k =
    MonoidMap.get k (fromList kvs)
        ===
        mconcat [vi | (ki, vi) <- kvs, ki == k]
    & cover 2
        (matchingKeyCount == 0)
        "matchingKeyCount == 0"
    & cover 2
        (matchingKeyCount == 1)
        "matchingKeyCount == 1"
    & cover 2
        (matchingKeyCount == 2)
        "matchingKeyCount == 2"
    & cover 2
        (matchingKeyCount >= 3)
        "matchingKeyCount >= 3"
  where
    matchingKeyCount =
        length $ filter ((== k) . fst) kvs

prop_fromList_mempty
    :: Test k v => ([(k, v)] -> MonoidMap k v) -> Property
prop_fromList_mempty fromList =
    fromList mempty === mempty

prop_fromList_mappend
    :: Test k v
    => ([(k, v)] -> MonoidMap k v) -> [(k, v)] -> [(k, v)] -> Property
prop_fromList_mappend fromList kvs1 kvs2 =
    fromList (kvs1 <> kvs2)
        ===
        fromList kvs1 <> fromList kvs2
    & cover 2
        (Set.disjoint ks1 ks2)
        "Set.disjoint ks1 ks2"
    & cover 2
        (not (Set.disjoint ks1 ks2))
        "not (Set.disjoint ks1 ks2)"
  where
    ks1 = Set.fromList (fst <$> kvs1)
    ks2 = Set.fromList (fst <$> kvs2)

prop_fromList_singleton
    :: Test k v => ([(k, v)] -> MonoidMap k v) -> k -> v -> Property
prop_fromList_singleton fromList k v =
    fromList [(k, v)] === MonoidMap.singleton k v
    & cover 2
        (v == mempty)
        "v == mempty"
    & cover 2
        (v /= mempty)
        "v /= mempty"

prop_fromList_foldMap_singleton
    :: Test k v => ([(k, v)] -> MonoidMap k v) -> [(k, v)] -> Property
prop_fromList_foldMap_singleton fromList kvs =
    fromList kvs
        ===
        F.foldMap (uncurry MonoidMap.singleton) kvs
    & cover 2
        (distinctKeyCount == length kvs)
        "distinctKeyCount == length kvs"
    & cover 2
        (distinctKeyCount /= length kvs)
        "distinctKeyCount /= length kvs"
  where
    distinctKeyCount = Set.size (Set.fromList (fst <$> kvs))

prop_fromList_toMap
    :: Test k v => ([(k, v)] -> MonoidMap k v) -> [(k, v)] -> Property
prop_fromList_toMap fromList kvs =
    MonoidMap.toMap m === Map.filter (/= mempty) o
    & cover 2
        (MonoidMap.nonNull m && nonNullCount m /= Map.size o)
        "MonoidMap.nonNull m && nonNullCount m /= Map.size o"
    & cover 2
        (MonoidMap.nonNull m && nonNullCount m == Map.size o)
        "MonoidMap.nonNull m && nonNullCount m == Map.size o"
  where
    m = fromList kvs
    o = Map.fromListWith (flip (<>)) kvs

prop_fromList_toList
    :: Test k v => ([(k, v)] -> MonoidMap k v) -> [(k, v)] -> Property
prop_fromList_toList fromList kvs =
    MonoidMap.toList m === Map.toList (Map.filter (/= mempty) o)
    & cover 2
        (MonoidMap.nonNull m && nonNullCount m /= Map.size o)
        "MonoidMap.nonNull m && nonNullCount m /= Map.size o"
    & cover 2
        (MonoidMap.nonNull m && nonNullCount m == Map.size o)
        "MonoidMap.nonNull m && nonNullCount m == Map.size o"
  where
    m = fromList kvs
    o = Map.fromListWith (flip (<>)) kvs

prop_toList_fromList
    :: Test k v
    => ([(k, v)] -> MonoidMap k v) -> MonoidMap k v -> Property
prop_toList_fromList fromList m =
    fromList (MonoidMap.toList m) === m
    & cover 2
        (MonoidMap.nonNull m)
        "MonoidMap.nonNull m"

prop_toList_sort
    :: Test k v => MonoidMap k v -> Property
prop_toList_sort m =
    List.sortOn fst (MonoidMap.toList m) === MonoidMap.toList m
    & cover 2
        (MonoidMap.nonNull m)
        "MonoidMap.nonNull m"

prop_fromListWith_get
    :: Test k v => Fun (v, v) v -> [(k, v)] -> k -> Property
prop_fromListWith_get (applyFun2 -> f) kvs k =
    MonoidMap.get k (MonoidMap.fromListWith f kvs)
        ===
        maybe mempty
            (F.foldl1 f)
            (NE.nonEmpty (snd <$> filter ((== k) . fst) kvs))
    & cover 2
        (matchingKeyCount == 0)
        "matchingKeyCount == 0"
    & cover 2
        (matchingKeyCount == 1)
        "matchingKeyCount == 1"
    & cover 2
        (matchingKeyCount == 2)
        "matchingKeyCount == 2"
    & cover 2
        (matchingKeyCount >= 3)
        "matchingKeyCount >= 3"
  where
    matchingKeyCount =
        length $ filter ((== k) . fst) kvs

prop_fromListWith_get_foldl1
    :: Test k v => Fun (v, v) v -> [(k, v)] -> k -> Property
prop_fromListWith_get_foldl1 (applyFun2 -> f) kvs k =
    MonoidMap.get k (MonoidMap.fromListWith f kvs)
        ===
        combine [vi | (ki, vi) <- kvs, ki == k]
    & cover 2
        (matchingKeyCount == 0)
        "matchingKeyCount == 0"
    & cover 2
        (matchingKeyCount == 1)
        "matchingKeyCount == 1"
    & cover 2
        (matchingKeyCount == 2)
        "matchingKeyCount == 2"
    & cover 2
        (matchingKeyCount >= 3)
        "matchingKeyCount >= 3"
  where
    combine [] = mempty
    combine vs = foldl1 f vs
    matchingKeyCount =
        length $ filter ((== k) . fst) kvs

prop_fromListWith_mappend_fromList
    :: Test k v => [(k, v)] -> Property
prop_fromListWith_mappend_fromList kvs =
    MonoidMap.fromListWith (<>) kvs === MonoidMap.fromList kvs
    & cover 2
        (distinctKeyCount == length kvs)
        "distinctKeyCount == length kvs"
    & cover 2
        (distinctKeyCount /= length kvs)
        "distinctKeyCount /= length kvs"
  where
    distinctKeyCount = Set.size (Set.fromList (fst <$> kvs))

--------------------------------------------------------------------------------
-- Conversion to and from ordinary maps
--------------------------------------------------------------------------------

prop_fromMap_get
    :: Test k v => (Map k v -> MonoidMap k v) -> Map k v -> k -> Property
prop_fromMap_get fromMap m k =
    MonoidMap.get k (fromMap m) === Map.findWithDefault mempty k m
    & cover 2
        (MonoidMap.get k (fromMap m) /= mempty)
        "MonoidMap.get k (fromMap m) /= mempty"
    & cover 0.1
        (MonoidMap.get k (fromMap m) == mempty && Map.member k m)
        "MonoidMap.get k (fromMap m) == mempty && Map.member k m"

prop_fromMap_toMap
    :: Test k v => (Map k v -> MonoidMap k v) -> Map k v -> Property
prop_fromMap_toMap fromMap o =
    MonoidMap.toMap m === Map.filter (/= mempty) o
    & cover 2
        (MonoidMap.nonNull m && nonNullCount m /= Map.size o)
        "MonoidMap.nonNull m && nonNullCount m /= Map.size o"
    & cover 2
        (MonoidMap.nonNull m && nonNullCount m == Map.size o)
        "MonoidMap.nonNull m && nonNullCount m == Map.size o"
  where
    m = fromMap o

prop_fromMapWith_fromMap
    :: Test k v
    => ((v -> v) -> Map k v -> MonoidMap k v) -> Map k v -> Property
prop_fromMapWith_fromMap fromMapWith m =
    fromMapWith id m === MonoidMap.fromMap m
    & cover 2
        (MonoidMap.nonNull (MonoidMap.fromMap m))
        "MonoidMap.nonNull (MonoidMap.fromMap m)"

prop_fromMapWith_get
    :: Test k v
    => ((v -> v) -> Map k v -> MonoidMap k v)
    -> Fun v v
    -> Map k v
    -> k
    -> Property
prop_fromMapWith_get fromMapWith (applyFun -> f) m k =
    MonoidMap.get k (fromMapWith f m)
        === maybe mempty f (Map.lookup k m)
    & cover 2
        (MonoidMap.nonNullKey k (fromMapWith f m))
        "MonoidMap.nonNullKey k (fromMapWith f m)"
    & cover 0.01
        (MonoidMap.nullKey k (fromMapWith f m) && Map.member k m)
        "MonoidMap.nullKey k (fromMapWith f m) && Map.member k m"

prop_fromMapWith_toMap
    :: Test k v
    => ((v -> v) -> Map k v -> MonoidMap k v)
    -> Fun v v
    -> Map k v
    -> Property
prop_fromMapWith_toMap fromMapWith (applyFun -> f) o =
    MonoidMap.toMap m === Map.filter (/= mempty) (Map.map f o)
    & cover 2
        (MonoidMap.nonNull m && nonNullCount m == Map.size o)
        "MonoidMap.nonNull m && nonNullCount m == Map.size o"
    & cover 0.01
        (MonoidMap.nonNull m && nonNullCount m /= Map.size o)
        "MonoidMap.nonNull m && nonNullCount m /= Map.size o"
  where
    m = fromMapWith f o

prop_toMap_fromMap
    :: Test k v => (Map k v -> MonoidMap k v) -> MonoidMap k v -> Property
prop_toMap_fromMap fromMap m =
    fromMap (MonoidMap.toMap m) === m

--------------------------------------------------------------------------------
-- Conversion from sets
--------------------------------------------------------------------------------

prop_fromSet_get
    :: Test k v => Fun k v -> Set k -> k -> Property
prop_fromSet_get (applyFun -> f) ks k =
    MonoidMap.get k (MonoidMap.fromSet f ks)
        ===
        (if Set.member k ks then f k else mempty)
    & cover 0.2
        (Set.member k ks && Null.null (f k))
        "Set.member k ks && Null.null (f k)"
    & cover 8.0
        (Set.member k ks && not (Null.null (f k)))
        "Set.member k ks && not (Null.null (f k))"
    & cover 0.2
        (not (Set.member k ks) && Null.null (f k))
        "not (Set.member k ks) && Null.null (f k)"
    & cover 8.0
        (not (Set.member k ks) && not (Null.null (f k)))
        "not (Set.member k ks) && not (Null.null (f k))"
