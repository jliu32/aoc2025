#!/usr/bin/env stack
-- stack --resolver lts-22.44 script --package containers --package split --package array --package mtl

import Control.Arrow ((>>>))
import Data.Array.Unboxed
import Data.List.Split (splitOn)

main =
    interact $
        readInput
            >>> applyAll [solveA, solveB]
            >>> map show
            >>> unlines
type Coord = (Int, Int)
type Input = [Coord]

readInput :: String -> Input
readInput = lines >>> map (splitOn "," >>> map read >>> toPair)

type Output = Int

solveA :: Input -> Output
solveA = pairs >>> map (uncurry Rect) >>> map area >>> maximum

solveB :: Input -> Output
solveB i = i >$> pairs >>> map (uncurry Rect) >>> filter (\r -> all (ok r) es) >>> map area >>> maximum
  where
    es = edges i
    ok r e = not (intersects e r) || inside e r

------------------------
-- Rect
data Rect = Rect Coord Coord

area :: Rect -> Int
area (Rect (r1, c1) (r2, c2)) = (abs (r1 - r2) + 1) * (abs (c1 - c2) + 1)

-- Edge
data Edge = Edge Coord Coord deriving (Show)

edges :: [Coord] -> [Edge]
edges (v : vs) = zipWith Edge (v : vs) (vs ++ [v])

rightOf :: Coord -> Coord -> Coord -> Bool
rightOf p q r = cross (q .-. p) (r .-. p) >= 0
  where
    cross (x1, y1) (x2, y2) = x1 * y2 - x2 * y1
    (x1, y1) .-. (x2, y2) = (x1 - x2, y1 - y2)

inside :: Edge -> Rect -> Bool
inside (Edge p q) (Rect c1 c2) = rightOf p q c1 && rightOf p q c2

intersects :: Edge -> Rect -> Bool
intersects (Edge (px, py) (qx, qy)) (Rect (cx, cy) (dx, dy))
    | px == py = between px cx dx && max py qy > min cy dy && min py qy < max cy dy
    | otherwise = between py cy dy && max px qx > min cx dx && min px qx < max cx dx
  where
    between a x y = a >= min x y && a <= max x y

------------------------

infixr 0 >$>
(>$>) = flip ($)

pairs :: [a] -> [(a, a)]
pairs [] = []
pairs (x : xs) = map (x,) xs ++ pairs xs

toPair :: [a] -> (a, a)
toPair [x, y] = (x, y)

applyAll :: [a -> b] -> a -> [b]
applyAll fs a = map ($ a) fs
