#!/usr/bin/env stack
-- stack --resolver lts-22.44 script --package containers --package split --package array --package mtl

import Control.Arrow ((>>>))
import Control.Monad.State
import Data.Array.Unboxed

main =
    interact $
        readInput
            >>> applyAll [solveA, solveB]
            >>> map show
            >>> unlines

type Input = ()

readInput :: String -> Input
readInput = lines >>> undefined

type Output = Int

solveA :: Input -> Output
solveA = const 0

solveB :: Input -> Output
solveB = const 0

------------------------

infixr 0 >$>
(>$>) = flip ($)

pairs :: [a] -> [(a, a)]
pairs [] = []
pairs (x : xs) = map (x,) xs ++ pairs xs

choose :: Int -> [a] -> [[a]]
choose 0 _ = [[]]
choose _ [] = []
choose k (x : xs) = map (x :) (choose (k - 1) xs) ++ choose k xs

toPair :: [a] -> (a, a)
toPair [x, y] = (x, y)

count :: (a -> Bool) -> [a] -> Int
count p = filter p >>> length

applyAll :: [a -> b] -> a -> [b]
applyAll fs a = map ($ a) fs

type Coord = (Int, Int)

above, below, lft, rght :: Coord -> Coord
above (r, c) = (r - 1, c)
below (r, c) = (r + 1, c)
lft (r, c) = (r, c - 1)
rght (r, c) = (r, c + 1)

mkArray :: (IArray UArray a) => [[a]] -> UArray Coord a
mkArray rows@(r : _) = listArray ((0, 0), (length rows - 1, length r - 1)) (concat rows)

-- indices
-- ixs :: (Ix i, IArray a e) => a i e -> [i]
-- ixs = range . bounds

neighbors :: Coord -> [Coord]
neighbors = applyAll [above, below, lft, rght]

neighbors8 :: Coord -> [Coord]
neighbors8 = applyAll [above, below, lft, rght, above . lft, above . rght, below . lft, below . rght]

inGrid :: (IArray UArray a) => UArray Coord a -> [Coord] -> [Coord]
inGrid = filter . inRange . bounds

data Interval = Interval Int Int deriving (Eq, Ord, Show, Read)

low, high :: Interval -> Int
low (Interval lo _) = lo
high (Interval _ hi) = hi

point :: Int -> Interval
point v = Interval v v

union, intersect :: Interval -> Interval -> Interval
Interval l1 h1 `union` Interval l2 h2 = Interval (min l1 l2) (max h1 h2)
Interval l1 h1 `intersect` Interval l2 h2 = Interval (max l1 l2) (min h1 h2)

subinterval :: Interval -> Interval -> Bool
subinterval i1 i2 = i1 `union` i2 == i2

sizeI :: Interval -> Int
sizeI i = high i - low i + 1

inside :: Int -> Interval -> Bool
inside x i = point x `subinterval` i

isEmpty :: Interval -> Bool
isEmpty i = low i > high i
