module HashSet
  ( Set,
    empty,
    size,
    member,
    insert,
    delete,
    fromList,
    filter,
    map,
    foldl,
    foldr,
    union,
  )
where

import Data.Hashable (Hashable, hash)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.List as List
import Prelude hiding (filter, foldl, foldr, map)
import qualified Prelude

data Set a = Set !Int (IntMap.IntMap [a])

empty :: Set a
empty = Set 0 IntMap.empty

size :: Set a -> Int
size (Set count _) = count

member :: (Eq a, Hashable a) => a -> Set a -> Bool
member value (Set _ buckets) =
  value `elem` IntMap.findWithDefault [] (hash value) buckets

insert :: (Eq a, Hashable a) => a -> Set a -> Set a
insert value original@(Set count buckets)
  | value `elem` bucket = original
  | otherwise = Set (count + 1) (IntMap.insert key (value : bucket) buckets)
  where
    key = hash value
    bucket = IntMap.findWithDefault [] key buckets

delete :: (Eq a, Hashable a) => a -> Set a -> Set a
delete value original@(Set count buckets)
  | value `notElem` bucket = original
  | otherwise = Set (count - 1) updated
  where
    key = hash value
    bucket = IntMap.findWithDefault [] key buckets
    updated = case List.delete value bucket of
      [] -> IntMap.delete key buckets
      rest -> IntMap.insert key rest buckets

fromList :: (Eq a, Hashable a) => [a] -> Set a
fromList = List.foldl' (flip insert) empty

foldl :: (b -> a -> b) -> b -> Set a -> b
foldl step initial (Set _ buckets) =
  IntMap.foldl (\acc bucket -> Prelude.foldl step acc bucket) initial buckets

foldr :: (a -> b -> b) -> b -> Set a -> b
foldr step initial (Set _ buckets) =
  IntMap.foldr (\bucket acc -> Prelude.foldr step acc bucket) initial buckets

filter :: (Eq a, Hashable a) => (a -> Bool) -> Set a -> Set a
filter predicate = foldr keep empty
  where
    keep value acc
      | predicate value = insert value acc
      | otherwise = acc

map :: (Eq b, Hashable b) => (a -> b) -> Set a -> Set b
map transform = foldr (\value acc -> insert (transform value) acc) empty

union :: (Eq a, Hashable a) => Set a -> Set a -> Set a
union left right = foldr insert left right

instance (Eq a, Hashable a) => Eq (Set a) where
  left == right =
    size left == size right
      && foldr (\value rest -> member value right && rest) True left

instance (Eq a, Hashable a) => Semigroup (Set a) where
  (<>) = union

instance (Eq a, Hashable a) => Monoid (Set a) where
  mempty = empty
