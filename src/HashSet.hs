module HashSet
  ( Set,
    empty,
    size,
    member,
    insert,
    delete,
    fromList,
    foldl,
    foldr,
    filter,
    map,
    union,
  )
where

import Data.Array (Array, accumArray, elems, (!), (//))
import Data.Hashable (Hashable, hash)
import qualified Data.List as List
import Prelude hiding (filter, foldl, foldr, map)
import qualified Prelude

data Set a = Set !Int !Int (Array Int [a])

empty :: Set a
empty = Set 0 8 (accumArray (flip (:)) [] (0, 7) [])

size :: Set a -> Int
size (Set count _ _) = count

bucketIndex :: (Hashable a) => Int -> a -> Int
bucketIndex capacity value = mod (hash value) capacity

member :: (Eq a, Hashable a) => a -> Set a -> Bool
member value (Set _ capacity buckets) =
  value `elem` (buckets ! bucketIndex capacity value)

insert :: (Eq a, Hashable a) => a -> Set a -> Set a
insert value original@(Set count capacity buckets)
  | value `elem` bucket = original
  | count == capacity = grow (count + 1) (capacity * 2) (value : concat (elems buckets))
  | otherwise = Set (count + 1) capacity (buckets // [(index, value : bucket)])
  where
    index = bucketIndex capacity value
    bucket = buckets ! index

grow :: (Hashable a) => Int -> Int -> [a] -> Set a
grow count capacity values =
  Set count capacity (accumArray (flip (:)) [] (0, capacity - 1) entries)
  where
    entries = [(bucketIndex capacity value, value) | value <- values]

delete :: (Eq a, Hashable a) => a -> Set a -> Set a
delete value original@(Set count capacity buckets)
  | value `notElem` bucket = original
  | otherwise = Set (count - 1) capacity (buckets // [(index, List.delete value bucket)])
  where
    index = bucketIndex capacity value
    bucket = buckets ! index

fromList :: (Eq a, Hashable a) => [a] -> Set a
fromList = List.foldl' (flip insert) empty

foldl :: (b -> a -> b) -> b -> Set a -> b
foldl f initial (Set _ _ buckets) =
  Prelude.foldl (Prelude.foldl f) initial (elems buckets)

foldr :: (a -> b -> b) -> b -> Set a -> b
foldr f initial (Set _ _ buckets) =
  Prelude.foldr (flip (Prelude.foldr f)) initial (elems buckets)

filter :: (Eq a, Hashable a) => (a -> Bool) -> Set a -> Set a
filter predicat input = foldl keep empty input
  where
    keep acc value
      | predicat value = insert value acc
      | otherwise = acc

map :: (Eq b, Hashable b) => (a -> b) -> Set a -> Set b
map transform input = foldl step empty input
  where
    step acc value = (insert . transform) value acc

union :: (Eq a, Hashable a) => Set a -> Set a -> Set a
union = foldr insert

instance (Eq a, Hashable a) => Eq (Set a) where
  left == right =
    size left == size right
      && foldr (\value rest -> member value right && rest) True left

instance (Eq a, Hashable a) => Semigroup (Set a) where
  (<>) = union

instance (Eq a, Hashable a) => Monoid (Set a) where
  mempty = empty
