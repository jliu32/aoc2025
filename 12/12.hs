#!/usr/bin/env stack
-- stack --resolver lts-22.44 script --package containers --package split --package array

import Control.Arrow ((>>>))
import Data.Array.Unboxed
import Data.List.Split (splitOn)

main =
    interact $
        readInput
            >>> applyAll [solveA, solveB]
            >>> map show
            >>> unlines

type Present = UArray (Int, Int) Bool
data Region = Region {regionSize :: (Int, Int), presentQuantity :: [Int]}
    deriving (Show)
data Input = Input {presents :: [Present], regions :: [Region]}
    deriving (Show)

readInput :: String -> Input
readInput = lines >>> splitOn [""] >>> (\gs -> Input (map readPresent (init gs)) (map readRegion (last gs)))

readPresent :: [String] -> Present
readPresent = drop 1 >>> map (map (== '#')) >>> mkArray

readRegion :: String -> Region
readRegion = words >>> (\(sz : cs) -> Region (readSize sz) (map read cs))

readSize :: String -> (Int, Int)
readSize = init >>> splitOn "x" >>> map read >>> toPair

type Output = Int

excessArea :: [Int] -> Region -> Int
excessArea pa (Region (r, c) cs) = r * c - sum (zipWith (*) cs pa)

presentArea :: Present -> Int
presentArea = elems >>> count id

solveA :: Input -> Output
solveA (Input ps ts) = count (\t -> excessArea pa t >= 0) ts
  where
    pa = map presentArea ps

solveB :: Input -> Output
solveB = const 0

------------------------
count :: (a -> Bool) -> [a] -> Int
count p = filter p >>> length

toPair :: [a] -> (a, a)
toPair [x, y] = (x, y)

applyAll :: [a -> b] -> a -> [b]
applyAll fs a = map ($ a) fs

mkArray :: (IArray UArray a) => [[a]] -> UArray (Int, Int) a
mkArray rows@(r : _) = listArray ((0, 0), (length rows - 1, length r - 1)) (concat rows)
