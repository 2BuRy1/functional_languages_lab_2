module Main (main) where

import Control.Monad (unless)
import Data.Hashable (Hashable)
import Structure
import System.Exit (exitFailure)
import Test.HUnit hiding (Testable)
import Test.QuickCheck

newtype IntSet = IntSet { getIntSet :: HS Int }
  deriving (Show)

instance Arbitrary IntSet where
  arbitrary = IntSet . fromListHS <$> arbitrary
  shrink (IntSet hs) = IntSet . fromListHS <$> shrink (toListHS hs)

fromListHS :: Hashable a => [a] -> HS a
fromListHS = foldr addElement mempty

toListHS :: HS a -> [a]
toListHS = foldrHS (:) []

testInsertPreservesMembership :: Test
testInsertPreservesMembership = TestCase $ do
  let hs = addElement 42 mempty :: HS Int
  assertBool "Inserted element should be present" (memberHS 42 hs)

testDeleteRemovesMembership :: Test
testDeleteRemovesMembership = TestCase $ do
  let hs :: HS Int
      hs = deleteElement 5 (fromListHS [1, 3, 5, 7])
  assertBool "Deleted element should be absent" (not (memberHS 5 hs))

testFilterKeepsOnlyMatching :: Test
testFilterKeepsOnlyMatching = TestCase $ do
  let hs :: HS Int
      hs = fromListHS [1 .. 10]
      filtered = filterHS even hs
  assertBool "All elements must satisfy predicate" (all even (toListHS filtered))
  assertBool "Non-matching element should be removed" (not (memberHS 5 filtered))

testFoldAggregatesValues :: Test
testFoldAggregatesValues = TestCase $ do
  let hs :: HS Int
      hs = fromListHS [1, 2, 3, 4]
      aggregated = foldlHS (+) 0 hs
  assertEqual "Fold should aggregate all elements" (sum (toListHS hs)) aggregated

unitTests :: Test
unitTests = TestList
  [ TestLabel "insert" testInsertPreservesMembership
  , TestLabel "delete" testDeleteRemovesMembership
  , TestLabel "filter" testFilterKeepsOnlyMatching
  , TestLabel "fold" testFoldAggregatesValues
  ]

prop_monoidLeftIdentity :: IntSet -> Bool
prop_monoidLeftIdentity (IntSet hs) = mempty <> hs == hs

prop_monoidRightIdentity :: IntSet -> Bool
prop_monoidRightIdentity (IntSet hs) = hs <> mempty == hs

prop_monoidAssociativity :: IntSet -> IntSet -> IntSet -> Bool
prop_monoidAssociativity (IntSet a) (IntSet b) (IntSet c) =
  (a <> b) <> c == a <> (b <> c)

prop_filterMatchesList :: Fun Int Bool -> IntSet -> Bool
prop_filterMatchesList (Fun _ predicate) (IntSet hs) =
  let expected = fromListHS (filter predicate (toListHS hs))
  in filterHS predicate hs == expected

prop_mapMatchesList :: Fun Int Int -> IntSet -> Bool
prop_mapMatchesList (Fun _ f) (IntSet hs) =
  let mapped = mapHS f hs
      expected = fromListHS (map f (toListHS hs))
  in mapped == expected

runProperty :: Testable prop => prop -> IO ()
runProperty prop = do
  result <- quickCheckResult prop
  unless (propertySucceeded result) exitFailure
  where
    propertySucceeded Success{} = True
    propertySucceeded _         = False

main :: IO ()
main = do
  resultCounts <- runTestTT unitTests
  unless (errors resultCounts == 0 && failures resultCounts == 0) exitFailure
  runProperty prop_monoidLeftIdentity
  runProperty prop_monoidRightIdentity
  runProperty prop_monoidAssociativity
  runProperty prop_filterMatchesList
  runProperty prop_mapMatchesList
