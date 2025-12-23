#!/usr/bin/env stack
-- stack --resolver lts-22.44 script --package containers --package split --package array --package mtl

import Control.Arrow ((>>>))
import Data.List (elemIndex)

main =
    interact $
        readInput
            >>> applyAll [solveA, solveB]
            >>> map show
            >>> unlines

type Input = [String]

readInput :: String -> Input
readInput = lines

type Output = Int

solveA :: Input -> Output
solveA = map (maximum . orderedPairs) >>> sum

solveB :: Input -> Output
solveB = map choose12 >>> sum

orderedPairs :: String -> [Int]
orderedPairs "" = []
orderedPairs (c : cs) = [read [c, d] | d <- cs] ++ orderedPairs cs

choose12 :: String -> Int
choose12 = choose 12 >>> read
  where
    choose 0 _ = []
    choose k xs =
        let (p, r) = splitAt (length xs - k + 1) xs
            m = maximum p
            Just i = elemIndex m p
         in m : choose (k - 1) (drop (i + 1) xs)

------------------------

applyAll :: [a -> b] -> a -> [b]
applyAll fs a = map ($ a) fs
