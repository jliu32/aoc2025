#!/usr/bin/env stack
-- stack --resolver lts-22.44 script --package containers --package split --package array --package mtl

{-# LANGUAGE RecordWildCards #-}

import Control.Arrow ((>>>))
import Control.Monad (forM, when)
import Control.Monad.ST
import Data.Array.ST
import Data.Function (on)
import Data.List (sort, sortBy)
import Data.List.Split (splitOn)
import Data.Maybe (catMaybes)
import Data.Ord (Down (..), comparing)

main =
    interact $
        readInput
            >>> applyAll [solveA, solveB]
            >>> map show
            >>> unlines

type Coord = [Int]
data Box = Box
    { idx :: !Int
    , coord :: !Coord
    }
    deriving (Eq, Show)
type Input = [Box]

readInput :: String -> Input
readInput = lines >>> map (splitOn "," >>> map read) >>> zip [0 ..] >>> map (uncurry Box)

type Output = Int

solveA :: Input -> Output
solveA boxes = boxes >$> prepareEdge >>> take 1000 >>> kruskal (length boxes)

solveB :: Input -> Output
solveB boxes = boxes >$> prepareEdge >>> largeCircuit (length boxes)

connect :: UnionFind s -> Edge -> ST s ()
connect uf (Edge b1 b2) = union uf (idx b1) (idx b2)

sizes :: UnionFind s -> Int -> ST s [Int]
sizes uf@(UnionFind{..}) n = do
    szs <- forM [0 .. n - 1] $ \i -> do
        p <- readArray parent i
        if p == i
            then do
                size <- readArray sz i
                return (Just size)
            else return Nothing
    return $ sortBy (comparing Down) (catMaybes szs)

kruskal :: Int -> [Edge] -> Int
kruskal n edgs = runST $ do
    uf <- new n
    mapM_ (connect uf) edgs
    szs <- sizes uf n
    return $ product (take 3 szs)

largeCircuit :: Int -> [Edge] -> Int
largeCircuit n edgs = runST $ do
    uf <- new n
    (Edge b1 b2) <- go n uf edgs
    return (head (coord b1) * head (coord b2))
  where
    go n uf (e@(Edge b1 b2) : es) = do
        c <- connected uf (idx b1) (idx b2)
        if c
            then go n uf es
            else do
                connect uf e
                if n == 2
                    then return e
                    else go (n - 1) uf es

------------------------

infixr 0 >$>
(>$>) = flip ($)

pairs :: [a] -> [(a, a)]
pairs [] = []
pairs (x : xs) = map (x,) xs ++ pairs xs

applyAll :: [a -> b] -> a -> [b]
applyAll fs a = map ($ a) fs

-----------------------
-- Edges
data Edge = Edge Box Box deriving (Eq, Show)

euclidean :: Coord -> Coord -> Int
euclidean p1 p2 = sum (map (^ 2) (zipWith (-) p1 p2))

instance Ord Edge where
    compare = compare `on` (\(Edge b1 b2) -> euclidean (coord b1) (coord b2))

prepareEdge :: Input -> [Edge]
prepareEdge = pairs >>> map (uncurry Edge) >>> sort

------------------------
-- UnionFind
type Node = Int
data UnionFind s = UnionFind
    { parent :: !(STUArray s Node Node)
    , sz :: !(STUArray s Node Int)
    }

new :: Int -> ST s (UnionFind s)
new n = UnionFind <$> newListArray (0, n - 1) [0 .. n - 1] <*> newArray (0, n - 1) 1

find :: UnionFind s -> Node -> ST s Node
find uf@(UnionFind{..}) x = do
    p <- readArray parent x
    if p /= x
        then do
            r <- find uf p
            writeArray parent x r
            return r
        else
            return x

connected :: UnionFind s -> Node -> Node -> ST s Bool
connected uf x y = (==) <$> find uf x <*> find uf y

union :: UnionFind s -> Node -> Node -> ST s ()
union uf@(UnionFind{..}) x y = do
    x <- find uf x
    y <- find uf y
    when (x /= y) $ do
        sx <- readArray sz x
        sy <- readArray sz y
        if sx < sy
            then do
                writeArray parent x y
                writeArray sz y (sx + sy)
            else do
                writeArray parent y x
                writeArray sz x (sx + sy)
