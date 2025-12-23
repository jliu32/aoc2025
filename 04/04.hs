#!/usr/bin/env stack
-- stack --resolver lts-22.44 script --package containers --package split --package array --package mtl

import Control.Arrow ((>>>))
import Control.Monad (guard)
import Data.Array.Unboxed
import Data.List (unfoldr)

main =
    interact $
        readInput
            >>> applyAll [solveA, solveB]
            >>> map show
            >>> unlines

type Input = UArray Coord Char

readInput :: String -> Input
readInput = lines >>> mkArray

type Output = Int

solveA :: Input -> Output
solveA a = count (< 4) $ map (numRoll a) $ indices a

numRoll :: Input -> Coord -> Int
numRoll a i = if a ! i == '@' then sum [1 | x <- inGrid a $ neighbors8 i, a ! x == '@'] else 8

solveB :: Input -> Output
solveB = sum . unfoldr forklift

removeRoll :: Input -> Coord -> (Int, (Coord, Char))
removeRoll a i = if a ! i == '@' && sum [1 | x <- inGrid a $ neighbors8 i, a ! x == '@'] < 4 then (1, (i, '.')) else (0, (i, a ! i))

forklift :: Input -> Maybe (Int, Input)
forklift a = do
    guard (changes > 0)
    return (changes, a')
  where
    c = map (removeRoll a) $ indices a
    changes = sum . map fst $ c
    a' = a // map snd c

------------------------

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

neighbors8 :: Coord -> [Coord]
neighbors8 = applyAll [above, below, lft, rght, above . lft, above . rght, below . lft, below . rght]

inGrid :: (IArray UArray a) => UArray Coord a -> [Coord] -> [Coord]
inGrid = filter . inRange . bounds
