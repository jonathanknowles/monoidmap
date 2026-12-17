{- HLINT ignore "Redundant bracket" -}
{- HLINT ignore "Use camelCase" -}

-- |
-- Copyright: © 2022–2026 Jonathan Knowles
-- License: Apache-2.0
--
-- Periodic sequences of deterministic permutations, with @O(1)@ random access.
--
-- This module provides functions for computing permutations of the numbers in
-- @[0 .. size - 1]@, for any positive @size@. Each permutation repeats
-- endlessly, forming a sequence with period @size@.
--
-- Each permutation starts at @0@ and repeatedly adds a fixed @increment@,
-- modulo the @size@:
--
-- @
-- 0, increment, 2 * increment, 3 * increment, ... (modulo size)
-- @
--
-- The @increment@ is always chosen to be coprime with the @size@ (their
-- greatest common divisor is @1@), so that every number is visited exactly
-- once before the sequence repeats.
--
-- Such a sequence is known as a Weyl sequence. See:
--
--  - <https://en.wikipedia.org/wiki/Weyl_sequence>
--  - <https://en.wikipedia.org/wiki/Full_cycle>
--
module Benchmark.Permutation
    ( Permutation
    , permutation
    , permute
    , spec
    )
    where

import Control.Applicative
    ( Applicative (pure) )
import Data.Bool
    ( otherwise )
import Data.Eq
    ( Eq ((==)) )
import Data.Function
    ( ($), (&), (.) )
import Data.Functor
    ( (<$>) )
import Data.List
    ( genericTake, sort )
import Data.Ord
    ( Ord ((<), (<=)) )
import Data.String
    ( String )
import Data.Word
    ( Word )
import Prelude
    ( Double
    , Floating (sqrt)
    , Fractional ((/))
    , Integral (mod)
    , Num ((*), (+), (-))
    , RealFrac (floor)
    , error
    , fromIntegral
    , gcd
    )
import Test.QuickCheck
    ( Arbitrary (..)
    , Gen
    , Property
    , Testable
    , checkCoverage
    , choose
    , cover
    , once
    , oneof
    , property
    , (===)
    )
import Test.Tasty
    ( TestTree, testGroup )
import Test.Tasty.QuickCheck
    ( testProperty )
import Text.Show
    ( Show, show )

-- | A permutation of a given @size@.
--
-- To create a permutation, use 'permutation'.
--
data Permutation = Permutation
    { size      :: !Word
    , increment :: !Word
    }
    deriving (Eq, Show)

-- | Creates a permutation of the given @size@.
--
-- The @increment@ is computed once, when the permutation is created, so that
-- every application of 'permute' to the permutation can share it.
--
-- This function is not defined for @size = 0@.
--
permutation :: Word -> Permutation
permutation size
    | size == 0 =
        error "permutation: not defined for a size of zero"
    | otherwise =
        Permutation {size, increment = chooseIncrement size}

-- | Computes the element at a given index of a permutation.
--
-- Each element depends only on its index, and not on any other element.
--
-- For example (illustrating periodic repetition):
--
-- @
-- >>> permute (permutation 8) <$> [0 .. 31]
-- [ 0, 3, 6, 1, 4, 7, 2, 5
-- , 0, 3, 6, 1, 4, 7, 2, 5
-- , 0, 3, 6, 1, 4, 7, 2, 5
-- , 0, 3, 6, 1, 4, 7, 2, 5
-- ]
-- @
--
permute :: Permutation -> Word -> Word
permute Permutation {size, increment} index =
    ((index `mod` size) * increment) `mod` size

-- | Computes the @increment@ for a permutation of the given @size@.
--
-- This is the largest number no greater than @size / φ@ that is coprime with
-- @size@, where @φ@ is the golden ratio.
--
-- The search always terminates, since:
--
--  - for @size > 1@: the search starts at @1@ or above, and @1@ is coprime
--    with @size@;
--  - for @size = 1@: the search starts and ends at @0@, and @0@ is coprime
--    with @1@.
--
-- This function is not defined for @size = 0@.
--
chooseIncrement :: Word -> Word
chooseIncrement size
    | size == 0 =
        error "chooseIncrement: not defined for a size of zero"
    | otherwise =
        search (floor (fromIntegral @Word @Double size / goldenRatio))
  where
    search s
        | gcd s size == 1 = s
        | otherwise       = search (s - 1)

-- | The golden ratio, @φ@.
--
goldenRatio :: Double
goldenRatio = (1 + sqrt 5) / 2

--------------------------------------------------------------------------------
-- Tests
--------------------------------------------------------------------------------

-- | Tests for the functions in this module.
--
spec :: TestTree
spec = testGroup "Permutation"
    [ prop
        "prop_permutation_coprime"
        (prop_permutation_coprime)
    , prop
        "prop_permutation_increment_range"
        (prop_permutation_increment_range)
    , prop
        "prop_permute_range"
        (prop_permute_range)
    , prop
        "prop_permute_permutation"
        (prop_permute_permutation)
    , prop
        "prop_permute_repetition"
        (prop_permute_repetition)
    , unit
        "unit_permute"
        (unit_permute)
    , unit
        "unit_chooseIncrement"
        (unit_chooseIncrement)
    ]

--------------------------------------------------------------------------------
-- Arbitrary values
--------------------------------------------------------------------------------

instance Arbitrary Permutation where
    arbitrary = permutation <$> genSize
      where
        genSize :: Gen Word
        genSize = choose (1, 2_000)

-- | A permutation together with an index.
--
data PermutationIndex = PermutationIndex Permutation Word
    deriving (Eq, Show)

instance Arbitrary PermutationIndex where
    arbitrary = do
        permutation@Permutation {size} <- arbitrary
        index <- genIndex size
        pure $ PermutationIndex permutation index
      where
        genIndex :: Word -> Gen Word
        genIndex size = oneof
            [ -- Choose an index within the first run:
              choose (0, size - 1)
            , -- Choose an index after the first run:
              choose (size, size * 1_000)
            ]

--------------------------------------------------------------------------------
-- Properties of 'permutation'
--------------------------------------------------------------------------------

-- The @increment@ of every permutation is coprime with its @size@, so that
-- the permutation visits every number in @[0 .. size - 1]@ exactly once
-- before it repeats.
--
prop_permutation_coprime :: Permutation -> Property
prop_permutation_coprime Permutation {size, increment} =
    gcd increment size === 1

-- The @increment@ of every permutation is less than its @size@.
--
prop_permutation_increment_range :: Permutation -> Property
prop_permutation_increment_range Permutation {size, increment} =
    property (increment < size)

--------------------------------------------------------------------------------
-- Properties of 'permute'
--------------------------------------------------------------------------------

-- Every index maps to a number in @[0 .. size - 1]@.
--
prop_permute_range :: PermutationIndex -> Property
prop_permute_range (PermutationIndex permutation index) =
    permute permutation index < size
    & cover 10
        (index < size)
        "index < size"
    & cover 10
        (size <= index)
        "size <= index"
  where
    Permutation {size} = permutation

-- Every run of @size@ consecutive indices maps to a permutation of
-- @[0 .. size - 1]@, regardless of where the run starts.
--
prop_permute_permutation :: PermutationIndex -> Property
prop_permute_permutation (PermutationIndex permutation start) =
    sort (permute permutation <$> genericTake size [start ..])
        === [0 .. size - 1]
    & cover 10
        (start < size)
        "start < size"
    & cover 10
        (size <= start)
        "size <= start"
  where
    Permutation {size} = permutation

-- Indices that are @size@ apart map to the same number, so that every run of
-- @size@ consecutive indices maps to the same permutation.
--
prop_permute_repetition :: PermutationIndex -> Property
prop_permute_repetition (PermutationIndex permutation index) =
    permute permutation (index + size)
        === permute permutation index
    & cover 10
        (index < size)
        "index < size"
    & cover 10
        (size <= index)
        "size <= index"
  where
    Permutation {size} = permutation

--------------------------------------------------------------------------------
-- Unit tests
--------------------------------------------------------------------------------

-- The whole permutation for each of the sizes from @1@ to @16@.
--
unit_permute :: UnitTests Word [Word]
unit_permute = UnitTests
    (\size -> permute (permutation size) <$> [0 .. size - 1])
    [ (01, [00])
    , (02, [00, 01])
    , (03, [00, 01, 02])
    , (04, [00, 01, 02, 03])
    , (05, [00, 03, 01, 04, 02])
    , (06, [00, 01, 02, 03, 04, 05])
    , (07, [00, 04, 01, 05, 02, 06, 03])
    , (08, [00, 03, 06, 01, 04, 07, 02, 05])
    , (09, [00, 05, 01, 06, 02, 07, 03, 08, 04])
    , (10, [00, 03, 06, 09, 02, 05, 08, 01, 04, 07])
    , (11, [00, 06, 01, 07, 02, 08, 03, 09, 04, 10, 05])
    , (12, [00, 07, 02, 09, 04, 11, 06, 01, 08, 03, 10, 05])
    , (13, [00, 08, 03, 11, 06, 01, 09, 04, 12, 07, 02, 10, 05])
    , (14, [00, 05, 10, 01, 06, 11, 02, 07, 12, 03, 08, 13, 04, 09])
    , (15, [00, 08, 01, 09, 02, 10, 03, 11, 04, 12, 05, 13, 06, 14, 07])
    , (16, [00, 09, 02, 11, 04, 13, 06, 15, 08, 01, 10, 03, 12, 05, 14, 07])
    ]

-- The @increment@ for every power of @2@ from @2^0@ to @2^10@.
--
unit_chooseIncrement :: UnitTests Word Word
unit_chooseIncrement = UnitTests
    (chooseIncrement)
    [ (0001, 0000)
    , (0002, 0001)
    , (0004, 0001)
    , (0008, 0003)
    , (0016, 0009)
    , (0032, 0019)
    , (0064, 0039)
    , (0128, 0079)
    , (0256, 0157)
    , (0512, 0315)
    , (1024, 0631)
    ]

--------------------------------------------------------------------------------
-- Utilities
--------------------------------------------------------------------------------

-- | Specifies a property with the given name, checking its coverage, in the
-- same way as 'prop' in the @monoidmap@ test suite.
--
prop :: Testable t => String -> t -> TestTree
prop name = testProperty name . checkCoverage

-- | A function, together with examples of its inputs and expected outputs.
--
data UnitTests input output =
    UnitTests (input -> output) [(input, output)]

-- | Specifies unit tests with the given name: one test for each example,
-- named after its input.
--
unit
    :: (Show input, Eq output, Show output)
    => String
    -> UnitTests input output
    -> TestTree
unit name (UnitTests function examples) =
    testGroup name
        [ testProperty (show input) (once $ function input === output)
        | (input, output) <- examples
        ]
