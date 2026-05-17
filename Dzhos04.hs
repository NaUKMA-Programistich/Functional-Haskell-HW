{-# OPTIONS_GHC -Wall #-}
module Dzhos04 where
import Data.List  

type GraphS = (Int,[(Int,Int)])            
type Graph  = [[Int]]

-- всі ребра графу
edges :: Graph -> [(Int,Int)]
edges gr = [(x,y) | x <- [0..length gr-1], y <- gr !! x]


-- Задача 1 ------------------------------------
isOrdinary :: Graph -> Bool 
isOrdinary gr = notExistLoop gr && notBothEdges gr && existPair gr

notExistLoop :: Graph -> Bool
notExistLoop gr = all(\(a, b) -> a /= b) (edges gr)

notBothEdges :: Graph -> Bool
notBothEdges gr = all (\xs -> notBothEdge xs) gr

notBothEdge :: [Int] -> Bool
notBothEdge [] = True
notBothEdge (x:xs) = if x `elem` xs then False else notBothEdge xs

existPair :: Graph -> Bool
existPair gr = all(\xs -> (calculateCountPair allEdge xs) == 2) allEdge
                  where allEdge = (edges gr)

calculateCountPair :: [(Int, Int)] -> (Int, Int) -> Int
calculateCountPair [] _ = 0
calculateCountPair ((a,b):xs) (x,y) = 
  if (a == x && b == y) || (a == y && b == x)
    then 1 + calculateCountPair xs (x,y)
    else calculateCountPair xs (x,y)

-- Задача 2 ------------------------------------
fromGraph :: Graph -> GraphS 
fromGraph gr = ((length gr - 1), x)
                  where x = edges gr

-- Задача 3 ------------------------------------
toGraph :: GraphS -> Graph 
toGraph (x, xs) = [refactorGraphs y xs | y <- [0..x]]

-- По першому індексу отримати всі звязки
filterEdgesByIndex :: Int -> [(Int, Int)] -> [(Int, Int)]
filterEdgesByIndex x xs = filter (\(a, _b) -> a == x) xs

-- Взяти масив вершин зі звязків
rebuildEdges :: [(Int, Int)] -> [Int]
rebuildEdges [] = []
rebuildEdges xs = map (\(_a, b) -> b) xs

refactorGraphs :: Int -> [(Int, Int)] -> [Int]
refactorGraphs x xs = rebuildEdges (filterEdgesByIndex x xs)

-- Задача 4 ------------------------------------
shortWay :: Graph -> Int -> Int -> [Int]
shortWay gr x y = let result = (filterByMin (filterByFirst (allWaysConcat gr y) x))
                  in if null result then [] else head result

filterByFirst :: [[Int]] -> Int -> [[Int]]
filterByFirst xss y = filter (\xs -> (head xs) == y) xss

filterByMin :: [[Int]] -> [[Int]]
filterByMin xss = filter(\xs -> (length xs) == (findMinLengh xss)) xss

findMinLengh :: [[Int]] -> Int
findMinLengh xss = minimum (map (\xs -> length xs) xss)

-- Задача 5 ------------------------------------
isConnecting :: Graph -> Bool 
isConnecting gr = any(\y -> isConnectingPoints gr (nodes gr) y) (nodes gr)

isConnectingPoints :: Graph -> [Int] -> Int -> Bool
isConnectingPoints gr xs x = all(\y -> isConnectingPoint xss y x) xs
                          where xss = allWaysConcat gr x 

isConnectingPoint :: [[Int]] -> Int -> Int -> Bool
isConnectingPoint xss x y = any(\xs -> isConnectingPointInternal xs x y) xss

isConnectingPointInternal :: [Int] -> Int -> Int -> Bool
isConnectingPointInternal [] _ _ = False 
isConnectingPointInternal xs x y = (head xs == x && last xs == y) || (head xs == y && last xs == x)

-- Задача 6 ------------------------------------
components :: Graph -> [[Int]] 
components gr = deleteDuplicates (componentsInternal gr)

componentsInternal :: Graph -> [[Int]]
componentsInternal gr = map(\x -> sort (goNodes gr x)) (nodes gr)

deleteDuplicates :: [[Int]] -> [[Int]]
deleteDuplicates [] = []
deleteDuplicates (x:xs) = x : deleteDuplicates (filter(\y -> y /= x) xs)

-- Задача 7 ------------------------------------
eccentricity :: Graph -> Int -> Int 
eccentricity gr x = maximum(map(\y -> length(shortWay gr x y) - 1) (nodes gr))

-- -- Задача 8 ------------------------------------
findDiameter :: Graph -> Int 
findDiameter gr = maximum(map(\x -> eccentricity gr x) (nodes gr))

findRadius :: Graph -> Int 
findRadius gr = minimum(map(\x -> eccentricity gr x) (nodes gr))

-- Задача 9 ------------------------------------
findCenter :: Graph -> [Int] 
findCenter gr = [y | y <- (nodes gr), (eccentricity gr y) == (findRadius gr)]

findMinEccentricity :: Graph -> [Int] -> Int
findMinEccentricity gr xs = minimum(map(\x -> eccentricity gr x) xs)

-- Задача 10 ------------------------------------
shortWayAll :: Graph -> Int -> Int -> [[Int]] 
shortWayAll gr x y = filterByMin (filterByFirst (allWaysConcat gr y) x)

---------------------Тестові дані - Графи -------
gr1S, gr2S:: GraphS
gr1S = (5,[(0,1),(0,2),(0,3),(1,0),(1,3),(1,4),
           (2,0),(2,4),(2,5),(3,0),(3,1),(4,1),(4,2),(5,2)])
gr2S = (7,[(0,1),(0,3),(1,0),(1,2),(2,1),(2,3),(3,0),(3,2),
           (4,5),(4,6),(5,4),(5,6), (6,4),(6,5)])

gr1, gr2:: Graph
gr1 = [[1,2,3],[0,3,4],[0,4,5],[0,1],[1,2],[2]]
gr2 = [[1,3],[0,2],[1,3],[0,2],[5,6],[4,6],[4,5],[]]
