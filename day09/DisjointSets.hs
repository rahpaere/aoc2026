module DisjointSets
  ( DisjointSets,
    find,
    find2,
    same,
    union,
    count,
    empty,
  )
where

import Control.Monad.State.Lazy
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Maybe

type DisjointSets a = Map a a

empty :: (Ord a) => DisjointSets a
empty = Map.empty

find :: (Eq a, Ord a) => a -> State (DisjointSets a) a
find x = do
  c <- get
  case Map.lookup x c of
    Nothing -> do
      modify $ Map.insert x x
      return x
    Just y ->
      if x == y
        then return x
        else do
          y' <- find y
          modify $ Map.insert x y'
          return y'

find2 :: (Eq a, Ord a) => a -> a -> State (DisjointSets a) (a, a)
find2 x y = do
  x' <- find x
  y' <- find y
  return (x', y')

same :: (Eq a, Ord a) => a -> a -> State (DisjointSets a) Bool
same x y = do
  (x', y') <- find2 x y
  return $ x' == y'

union :: (Eq a, Ord a) => a -> a -> State (DisjointSets a) ()
union x y = do
  (x', y') <- find2 x y
  modify $ Map.insert x' y'

count :: (Eq a) => DisjointSets a -> Int
count = Map.size . Map.filterWithKey (==)
