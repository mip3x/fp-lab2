{-# LANGUAGE OverloadedStrings #-}

module Main where

import Control.Monad (unless)
import qualified Data.Set as Reference
import qualified HashSet as Set
import Hedgehog (Gen, Group (..), Property, assert, checkSequential, forAll, forAllWith, property, (===))
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import System.Exit (exitFailure)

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
  unless passed exitFailure
