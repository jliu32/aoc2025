#!/usr/bin/env stack
-- stack --resolver lts-22.44 script --package containers --package split --package array --package MemoTrie

import Control.Arrow ((>>>))
import qualified Data.Map as M
import Data.MemoTrie

main =
    interact $
        readInput
            >>> applyAll [solveA, solveB]
            >>> map show
            >>> unlines

type Device = String
type Input = M.Map Device [Device]

readInput :: String -> Input
readInput = lines >>> map (words >>> (\(d : ds) -> (init d, ds))) >>> M.fromList

type Output = Int

solveA :: Input -> Output
solveA g = countPaths g "you" "out"

solveB :: Input -> Output
solveB g =
    countPaths g "svr" "fft" * countPaths g "fft" "dac" * countPaths g "dac" "out"
        + countPaths g "svr" "dac" * countPaths g "dac" "fft" * countPaths g "fft" "out"

countPaths :: Input -> Device -> Device -> Int
countPaths g = f
  where
    f = memo2 $ \from to ->
        if from == to
            then 1
            else sum [f next to | next <- M.findWithDefault [] from g]

------------------------

applyAll :: [a -> b] -> a -> [b]
applyAll fs a = map ($ a) fs
