#!/usr/bin/env stack
-- stack --resolver lts-22.44 script --package containers --package split --package array

import Control.Arrow ((>>>))
import Data.List.Split (chunksOf, splitOn)

-- import Data.List (nub)

main =
    interact $
        readInput
            >>> applyAll [solveA, solveB]
            >>> map show
            >>> unlines

type Input = [(Integer, Integer)]

readInput :: String -> Input
readInput = splitOn "," >>> map (splitOn "-" >>> map read >>> toPair)

type Output = Integer

solveA :: Input -> Output
solveA ids = sum $ concatMap (get invalidA) ids

solveB :: Input -> Output
solveB ids = sum $ concatMap (get invalidB) ids

get :: (Integer -> Bool) -> (Integer, Integer) -> [Integer]
get invalid (a, b) = filter invalid [a .. b]

invalidA :: Integer -> Bool
invalidA x =
    let s = show x
        l = length s
        (a, b) = splitAt (l `div` 2) s
     in (even l && a == b)

invalidB :: Integer -> Bool
invalidB x =
    let s = show x
        l = length s
     in or [all (== take k s) (chunksOf k s) | k <- factors l]

-- in or [length (nub (chunksOf k s)) == 1 | k <- factors l]

factors :: Int -> [Int]
factors n = [d | d <- [1 .. n `div` 2], n `mod` d == 0]

------------------------

toPair :: [a] -> (a, a)
toPair [x, y] = (x, y)

applyAll :: [a -> b] -> a -> [b]
applyAll fs a = map ($ a) fs
