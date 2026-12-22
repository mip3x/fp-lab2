{-# LANGUAGE OverloadedStrings #-}

module Main where

import Control.Monad (unless)
import Data.Hashable (Hashable (hashWithSalt))
import qualified Data.Set as Reference
import qualified HashSet as Set
import Hedgehog (Gen, Group (..), Property, assert, checkSequential, forAll, forAllWith, property, (===))
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import System.Exit (exitFailure)
import qualified Test.HUnit as Unit

newtype Collision = Collision Int
  deriving (Eq)

instance Hashable Collision where
  hashWithSalt salt _ = salt

sample :: Set.Set Int
sample = Set.fromList [1, 2, 3]

unitTests :: Unit.Test
unitTests =
  Unit.TestList
    [ Unit.TestLabel "empty" $ Unit.TestCase $ do
        Unit.assertEqual "size" 0 (Set.size (Set.empty :: Set.Set Int))
        Unit.assertBool "missing element" (not (Set.member 1 (Set.empty :: Set.Set Int))),
      Unit.TestLabel "duplicate and immutability" $ Unit.TestCase $ do
        let updated = Set.insert 4 (Set.insert 1 sample)
        Unit.assertEqual "size after insertion" 4 (Set.size updated)
        Unit.assertBool "original is unchanged" (not (Set.member 4 sample)),
      Unit.TestLabel "collisions and equality" $ Unit.TestCase $ do
        let a = Collision 1
            b = Collision 2
            original = Set.fromList [a, b]
            updated = Set.delete a original
        Unit.assertBool "order does not affect equality" (original == Set.fromList [b, a])
        Unit.assertBool "different members with the same hash" (Set.fromList [a] /= Set.fromList [b])
        Unit.assertBool "only the requested element is removed" (not (Set.member a updated) && Set.member b updated)
        Unit.assertEqual "size after deletion" 1 (Set.size updated)
        Unit.assertBool "deleting an absent member changes nothing" (Set.delete a updated == updated),
      Unit.TestLabel "filter and map" $ Unit.TestCase $ do
        Unit.assertBool "filter" (Set.filter odd sample == Set.fromList [1, 3])
        Unit.assertBool "map removes duplicates" (Set.map (const 'a') sample == Set.fromList ['a']),
      Unit.TestLabel "folds" $
        Unit.TestCase $
          do
            Unit.assertEqual "sum through foldl" 6 (Set.foldl (+) 0 sample)
            Unit.assertEqual "product through foldr" 6 (Set.foldr (*) 1 sample),
      Unit.TestLabel
        "growth preserves elements"
        $ Unit.TestCase
        $ do
          let values = [1 .. 40 :: Int]
              original = Set.fromList values
              updated = Set.delete 9 original
          Unit.assertEqual "size after growth" 40 (Set.size original)
          Unit.assertBool "all elements survive growth" (all (`Set.member` original) values)
          Unit.assertEqual "size after delete" 39 (Set.size updated)
          Unit.assertBool
            "remaining elements are searchable"
            (all (`Set.member` updated) (filter (/= 9) values))
          Unit.assertBool "deleted element is gone" (not (Set.member 9 updated))
          Unit.assertBool "old set still contains it" (Set.member 9 original)
    ]

genValues :: Gen [Int]
genValues = Gen.list (Range.linear 0 10) (Gen.int (Range.linear (-10) 10))

showSet :: Set.Set Int -> String
showSet s = show (Set.foldr (:) [] s)

genSet :: Gen (Set.Set Int)
genSet = fmap Set.fromList genValues

genSetPair :: Gen (Set.Set Int, Reference.Set Int)
genSetPair = fmap makePair genValues
  where
    makePair values = (Set.fromList values, Reference.fromList values)

showSetPair :: (Set.Set Int, Reference.Set Int) -> String
showSetPair (actual, expected) =
  "My Set: " ++ showSet actual ++ ", Data.Set: " ++ show expected

propIdentity :: Property
propIdentity = property $ do
  s <- forAllWith showSet genSet
  assert (mempty <> s == s)
  assert (s <> mempty == s)

propAssociative :: Property
propAssociative = property $ do
  a <- forAllWith showSet genSet
  b <- forAllWith showSet genSet
  c <- forAllWith showSet genSet
  assert ((a <> b) <> c == a <> (b <> c))

propInsertDelete :: Property
propInsertDelete = property $ do
  (s, reference) <- forAllWith showSetPair genSetPair
  x <- forAll (Gen.int (Range.linear (-25) 25))
  y <- forAll (Gen.int (Range.linear (-25) 25))

  let actual = Set.delete y (Set.insert x s)
      expected = Reference.delete y (Reference.insert x reference)

  Set.size actual === Reference.size expected
  assert (all (`Set.member` actual) (Reference.toList expected))

propFilterMap :: Property
propFilterMap = property $ do
  (s, reference) <- forAllWith showSetPair genSetPair

  let actual = Set.map abs (Set.filter odd s)
      expected = Reference.map abs (Reference.filter odd reference)

  Set.size actual === Reference.size expected
  assert (all (`Set.member` actual) (Reference.toList expected))

main :: IO ()
main = do
  counts <- Unit.runTestTT unitTests
  passed <-
    checkSequential
      ( Group
          "Set API"
          [ ("empty is a two-sided identity", propIdentity),
            ("union is associative", propAssociative),
            ("insert and delete match Data.Set", propInsertDelete),
            ("filter and map match Data.Set", propFilterMap)
          ]
      )
  unless (passed && Unit.errors counts == 0 && Unit.failures counts == 0) exitFailure
