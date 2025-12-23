#!/usr/bin/env stack
-- stack --resolver lts-22.44 script --package containers --package split --package array --package mtl

{-# LANGUAGE LambdaCase #-}

import Control.Arrow ((>>>))
import Data.List (transpose)
import Data.List.Split (splitWhen)

main =
    interact $
        applyAll [readInputA >>> solve, readInputB >>> solve]
            >>> map show
            >>> unlines

type Input = [Problem]
data Problem = Problem {numbers :: [Int], op :: String}

readInputA :: String -> Input
readInputA = lines >>> map words >>> transpose >>> map readProblem
  where
    readProblem ws = Problem (map read (init ws)) (last ws)

readInputB :: String -> Input
readInputB i = zipWith Problem nums ops
  where
    nums = i >$> lines >>> init >>> transpose >>> map words >>> splitWhen (== []) >>> map (concatMap (map read))
    ops = i >$> lines >>> last >>> words

type Output = Int

solve :: Input -> Output
solve = map eval >>> sum

eval :: Problem -> Int
eval (Problem ns op) = foldl (evalOp op) (opId op) ns
  where
    evalOp = \case "+" -> (+); "*" -> (*)
    opId = \case "+" -> 0; "*" -> 1

------------------------

applyAll :: [a -> b] -> a -> [b]
applyAll fs a = map ($ a) fs

infixr 0 >$>
(>$>) = flip ($)
