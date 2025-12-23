#!/usr/bin/env stack
-- stack --resolver lts-22.44 script --package containers --package split --package array --package sbv

import Control.Arrow ((>>>))
import Control.Monad (forM_)
import Data.Bits
import Data.List.Split (splitOn)
import Data.Maybe (catMaybes)
import Data.SBV

main = do
    input <- getContents
    let ms = readInput input
    rA <- solveA ms
    print rA
    rB <- solveB ms
    print rB

type Input = [Machine]
data Machine = Machine {lights :: SWord64, button :: [[SWord64]], joltage :: [SInteger]}
    deriving (Show)

readInput :: String -> Input
readInput = lines >>> map readMachine

readMachine :: String -> Machine
readMachine s = Machine (readLights w) (map readButton (init ws)) (readJoltage (last ws))
  where
    (w : ws) = words s
    trim = drop 1 . reverse . drop 1 . reverse
    readLights = trim >>> foldr (\b n -> (if b == '#' then 1 else 0) .|. (n `shiftL` 1)) 0
    readButton = trim >>> splitOn "," >>> map (literal . read)
    readJoltage = trim >>> splitOn "," >>> map (literal . read)

type Output = Integer

runOpt :: ConstraintSet -> IO (Maybe Integer)
runOpt p = do
    r <- optimize Lexicographic p
    return $ case r of
        LexicographicResult z@Satisfiable{} -> (getModelValue @SMTResult @Integer) "press" z
        _ -> Nothing

solveA :: Input -> IO Output
solveA ms = do
    r <- mapM (runOpt . constrainA) ms
    return $ sum $ catMaybes r

solveB :: Input -> IO Output
solveB ms = do
    r <- mapM (runOpt . constrainB) ms
    return $ sum $ catMaybes r

constrainA :: Machine -> ConstraintSet
constrainA (Machine l bs _) = do
    let buttons = map (foldr (\b n -> n .|. (1 `sShiftLeft` b)) 0) bs
    mult <- sBools ["m" ++ show i | i <- [0 .. length bs - 1]]
    let result = foldr xor 0 [ite m b 0 | (b, m) <- zip buttons mult]
    constrain $ result .== l
    let press = sum (map oneIf mult) :: SWord64
    minimize "press" press

constrainB :: Machine -> ConstraintSet
constrainB (Machine _ bs js) = do
    mult <- sIntegers ["m" ++ show i | i <- [0 .. length bs - 1]]
    forM_ mult $ \m -> constrain $ m .>= 0
    forM_ (zip [0 ..] js) $ \(i, jolt) -> do
        let vars = [ite (literal i `sElem` b) m 0 | (b, m) <- zip bs mult]
        constrain $ sum vars .== jolt
    let press = sum mult
    minimize "press" press
