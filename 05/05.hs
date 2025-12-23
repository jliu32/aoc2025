#!/usr/bin/env stack
-- stack --resolver lts-22.44 script --package containers --package split --package array --package mtl

import Control.Arrow ((>>>))
import Data.List.Split (splitOn)

main =
    interact $
        readInput
            >>> applyAll [solveA, solveB]
            >>> map show
            >>> unlines

data Input = Input {ranges :: [Interval], ingrs :: [Int]}

readInput :: String -> Input
readInput = lines >>> splitOn [""] >>> \[rs, is] -> Input (map readRange rs) (map read is)

readRange :: String -> Interval
readRange = splitOn "-" >>> map read >>> toPair >>> uncurry Interval

type Output = Int

solveA :: Input -> Output
solveA (Input rs is) = count (\i -> any (i `inside`) rs) is

solveB :: Input -> Output
solveB (Input rs _) = sum . map sizeI $ foldr insertRange [] rs

insertRange :: Interval -> [Interval] -> [Interval]
insertRange i [] = [i]
insertRange i (j : js)
    | not (isEmpty (i `intersect` j)) = insertRange (i `union` j) js
    | otherwise = j : insertRange i js

------------------------

toPair :: [a] -> (a, a)
toPair [x, y] = (x, y)

count :: (a -> Bool) -> [a] -> Int
count p = filter p >>> length

applyAll :: [a -> b] -> a -> [b]
applyAll fs a = map ($ a) fs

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
