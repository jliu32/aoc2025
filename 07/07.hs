#!/usr/bin/env stack
-- stack --resolver lts-22.44 script --package containers --package split --package array --package mtl

{-# LANGUAGE LambdaCase #-}

import Control.Arrow ((>>>))
import Data.Bits

main =
    interact $
        readInput
            >>> applyAll [solveA, solveB]
            >>> map show
            >>> unlines

type Input = [[Int]]

readInput :: String -> Input
readInput = lines >>> map (map (\case '.' -> 0; _ -> 1))

type Output = Int

solveA :: Input -> Output
solveA i = sum . map fst $ scanl (\(_, nb) s -> next nb s) (0, head xi) (tail xi)
  where
    xi = map bitsToInt i

solveB :: Input -> Output
solveB (start : ss) = sum $ foldl timeline start ss

bitsToInt :: [Int] -> Integer
bitsToInt = foldl (\acc b -> acc * 2 + fromIntegral b) 0

next :: Integer -> Integer -> (Int, Integer)
next b s = (popCount s', nb)
  where
    s' = b .&. s
    nb = (s' .<<. 1) .|. (s' .>>. 1) .|. ((b .|. s) .^. s)

timeline :: [Int] -> [Int] -> [Int]
timeline b s = b'
  where
    s' = zipWith (*) b s
    block = zipWith (-) b s'
    b' = zipWith (+) (zipWith (+) block (0 : s')) (tail s' ++ [0])

------------------------

infixr 0 >$>
(>$>) = flip ($)

count :: (a -> Bool) -> [a] -> Int
count p = filter p >>> length

applyAll :: [a -> b] -> a -> [b]
applyAll fs a = map ($ a) fs
