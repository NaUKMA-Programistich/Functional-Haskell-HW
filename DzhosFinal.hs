{-# OPTIONS_GHC -Wall #-}
module Dzhos00 where

data Quaternion = Quaternion Double Double Double Double 
                  deriving (Eq)

data Tree23 a  = Leaf a   
               | Fork2 (Tree23 a) a (Tree23 a) 
               | Fork3 (Tree23 a) a (Tree23 a) a (Tree23 a)
               | Null23     -- порожнє 2-3-дерево!!!
               deriving (Eq, Show)

-- show (Quaternion 4 5 (-6.89) 7) ==  "4.0+5.0i-6.89j+7.0k"
-- show (Quaternion (-6.89) 0 0 0.0 ) == "-6.89+0.0i+0.0j+0.0k"
-- Задача  1 -----------------------------------------
instance Show Quaternion where
    show (Quaternion r i j k) = 
        showFirstDouble r  ++ showDouble i ++ "i" ++ showDouble j ++ "j" ++ showDouble k ++ "k"

showDouble :: Double -> String
showDouble (x) = 
        if x < 0 
            then "-" ++ show (-x) 
            else "+" ++ show x

showFirstDouble :: Double -> String
showFirstDouble (x) = 
        if x < 0 
            then "-" ++ show (-x) 
            else show x

-- show (plusQuaternion (Quaternion 1 1 1 1) (Quaternion 2 2 2 6)) == "3.0+3.0i+3.0j+7.0k"
-- Задача 2 -----------------------------------------
plusQuaternion :: Quaternion -> Quaternion -> Quaternion
plusQuaternion (Quaternion r1 i1 j1 k1) (Quaternion r2 i2 j2 k2) = 
    Quaternion (r1 + r2) (i1 + i2) (j1 + j2) (k1 + k2)

-- show (timesQuaternion (Quaternion 1 1 1 1) (Quaternion 2 2 2 6)) == "-8.0+8.0i+0.0j+8.0k"
-- Задача 3 -----------------------------------------
timesQuaternion :: Quaternion -> Quaternion -> Quaternion
timesQuaternion (Quaternion r1 i1 j1 k1) (Quaternion r2 i2 j2 k2) = Quaternion calculateR calculateI calculateJ calculateK
    where 
        calculateR = (r1 * r2) - (i1 * i2) - (j1 * j2) - (k1 * k2)
        calculateI = (r1 * i2) + (i1 * r2) + (j1 * k2) - (k1 * j2)
        calculateJ = (r1 * j2) - (i1 * k2) + (j1 * r2) + (k1 * i2)
        calculateK = (r1 * k2) + (i1 * j2) - (j1 * i2) + (k1 * r2)

--- Задача 4 ----------------------------------------
instance Num Quaternion  where
    (+)   = plusQuaternion
    (*)   = timesQuaternion
    negate (Quaternion r i j k) = Quaternion (-r) (-i) (-j) (-k)
    fromInteger number = Quaternion (fromInteger number) 0 0 0
    abs (Quaternion r i j k) = Quaternion (absQuaternion (Quaternion r i j k)) 0 0 0
    signum (Quaternion r i j k) = signumQuaternion (Quaternion r i j k)
    


absQuaternion :: Quaternion -> Double
absQuaternion (Quaternion r i j k) = (sqrt (r * r + i * i + j * j + k * k))

signumQuaternion :: Quaternion -> Quaternion
signumQuaternion (Quaternion r i j k) = Quaternion (r / abs) (i / abs) (j / abs) (k / abs)
    where abs = absQuaternion (Quaternion r i j k)

type Graph = [[Int]]
type Graphs = [(Int, Int)]

-- сусіди вершини v в графі g
adj :: Graph -> Int -> [Int] 
adj g v = g !! v

-- всі вершини графа g
nodes :: Graph -> [Int]
nodes g = [0..(length g -1)]

allWays :: Graph -> Int -> [[[Int]]]
allWays gr v = until condW (stepW gr) [[[v]]]

allWaysConcat :: Graph -> Int -> [[Int]]
allWaysConcat gr v = concat (allWays gr v)

condW :: ([[[Int]]]) -> Bool
condW wss = null (head wss)  

stepW :: Graph -> [[[Int]]] -> [[[Int]]]
stepW gr wss@(wsn:_) = [t:w | w@(x:xs) <- wsn, notElem x xs, t <- gr!!x] : wss
stepW _ []  = error "allWays:stepW"

buildAllGraphs :: Graph -> Graphs
buildAllGraphs graph = [(x,y) | x <- nodes graph, y <- graph !! x]  

-- Турнір – це граф у якого довільні дві вершини з`єднані рівно одним ребром

-- isTournament gr1 == False
-- isTournament gr2 == True
-- Задача 5 ----------------------------------------
isTournament :: Graph -> Bool
isTournament graph = all(\x -> isTournamentNode x graph) (nodes graph)

isTournamentNode :: Int -> Graph -> Bool
isTournamentNode node graph = filterSize
    where
        graphs = buildAllGraphs graph
        size = (length graph)
        filterByNode = filter(\(x, y) -> x == node || y == node) graphs
        mapBySort = node : map(\(x, y) -> if x == node then y else x) filterByNode
        filterSize = (length mapBySort) == size

-- gamiltonWay gr1 == Nothing
-- gamiltonWay gr2 == Just [0,4,1,3,2,0] 
-- Задача 6 -----------------------------------------
gamiltonWay :: Graph -> Maybe [[Int]]
gamiltonWay graph = result
    where 
        allPaths = allWaysConcat graph 0
        filterByEndZero = filter(\x -> head x == 0) allPaths
        filterBySize = filter(\x -> length x == length graph + 1) filterByEndZero
        reverseResult = map(\x -> reverse x) filterBySize
        result = if null filterBySize then Nothing else Just (reverseResult)

-- isAcyclic [[1],[2],[]] == True
-- isAcyclic gr1 == True
-- isAcyclic gr3 == False
-- Задача 7 -----------------------------------------
isAcyclic :: Graph -> Bool 
isAcyclic graph = all(\x -> isAcyclicNode x graph) (nodes graph)

isAcyclicNode :: Int -> Graph -> Bool
isAcyclicNode node graph = length filterByStart == 0
    where
        allEdges = allWaysConcat graph node 
        filterBySize = filter(\x -> length x > 1) allEdges
        filterByStart = filter(\x -> head x == node) filterBySize

isAcyclicNodePredicates :: Int -> [Int] -> Bool
isAcyclicNodePredicates node edge = 
    if (length edge > 1) 
        then ((head edge == node) && (last edge == node) )
        else False

-- isTopolSort  [[1],[2],[]] [0,2,1] == False
-- isTopolSort gr1  [0,1,2,3,4] == True
-- Задача 8 -----------------------------------------
isTopolSort :: Graph -> [Int] -> Bool
isTopolSort _ [] = False
isTopolSort graph list = result
    where
        findAllEdgesByHead = allWaysConcat graph (head list)
        reverseTopolEdges = map(\x -> reverse x) findAllEdgesByHead
        filterByList = filter(\x -> x == list) reverseTopolEdges
        result = if null filterByList then False else True


-- longWay gr3 4 3 == Just [4,0,1,2,3]
-- longWay gr2 0 4 == Just [0,3,2,4]
-- Задача 9 -----------------------------------------
longWay :: Graph -> Int -> Int -> Maybe [Int]
longWay graph a b = result
    where 
        allEdges = allWaysConcat graph a
        filterEdges = filter(\x -> head x == b) allEdges
        reverseEdges = map(\x -> reverse x) filterEdges
        checkDuplicate = filter(\x -> length (existsDifferent x) == (length x)) reverseEdges
        result = 
            if null checkDuplicate 
                then Nothing 
                else Just (head checkDuplicate)

-- попарно різні вершини
existsDifferent :: [Int] -> [Int]
existsDifferent xs = [x | (x,y) <- zip xs [0..], notElem x (take y xs)]

-- merge [1,4,7] [4,5,7,9] == [1,4,5,7,9]
--- Задача 10 ----------------------------------------
merge :: [Int] -> [Int] -> [Int]
merge [] ys = ys
merge xs [] = xs
merge (x:xs) (y:ys) = 
    if x < y
        then 
            if x /= head mergeXs 
                then x:mergeXs
                else mergeXs
        else 
            if y /= head mergeYs 
                then y:mergeYs
                else mergeYs
    where 
        mergeXs = merge xs (y:ys)
        mergeYs = merge (x:xs) ys

-- intToString 543 16 == "21f"
-- intToString 543 6 == "2303"
--- Задача 11 ----------------------------------------
intToString :: Int -> Int -> String
intToString number format = if (number < format) then (parseFormat number) else parseNumber
    where
        parseNumber = (intToString calculateRank format) ++ (parseFormat caluclateElseRank)
        calculateRank = (div number format)
        caluclateElseRank = (mod number format)
        parseFormat number = case number of 
            0 -> "0"
            1 -> "1"
            2 -> "2"
            3 -> "3"
            4 -> "4"
            5 -> "5"
            6 -> "6"
            7 -> "7"
            8 -> "8"
            9 -> "9"
            10 -> "a"
            11 -> "b"
            12 -> "c"
            13 -> "d"
            14 -> "e"
            15 -> "f"
            _ -> show number

-- stringToInt 10 "56a" == Nothing
-- stringToInt 16 "21f" == Just 543
--- Задача 12 ----------------------------------------
stringToInt :: Int -> String -> Maybe Int
stringToInt format number =  
    if (parseUnrealNumber) 
        then Nothing
        else Just (parseNumber)
    where
        parseNumber = foldl(\x y -> x * format + y) 0 parseStr
        parseUnrealNumber = any(\x -> (x == -1) || (x >= format)) parseStr
        parseStr = map(\x -> parseChar x) number
        parseChar char = case char of 
            '0' -> 0
            '1' -> 1
            '2' -> 2
            '3' -> 3
            '4' -> 4
            '5' -> 5
            '6' -> 6
            '7' -> 7
            '8' -> 8
            '9' -> 9
            'a' -> 10
            'b' -> 11
            'c' -> 12
            'd' -> 13
            'e' -> 14
            'f' -> 15
            _ -> -1

breaks :: [a] -> [[[a]]]
breaks []   = [[]] 
breaks [x]  = [[[x]]]
breaks (x:xs) = 
    let xsss = breaks xs   
        ysss1 = map(\(ys:yss) -> [x]: (ys:yss)) xsss
        ysss2 = map(\(ys:yss) -> (x:ys):yss) xsss
    in  ysss2 ++ ysss1

-- genExpr 5432 12 == ["5+4-3*2"]
--- Задача 13 ----------------------------------------
genExpr :: Int -> Int -> [String]
genExpr number result = [""]
    where 
        variants = (breaks (show number))

-- genExprBracket 5432 12 == ["(((5+4)-3)*2)","((5+(4-3))*2)"]
--- Задача 14 ----------------------------------------
genExprBracket :: Int -> Int -> [String]
genExprBracket = undefined


-- isTree23 (Fork2 (Leaf 0) 1 (Leaf 2)) == False
-- isTree23 tr3 == True
--- Задача 15 ----------------------------------------
isTree23 :: (Ord a) => Tree23 a -> Bool 
isTree23 = undefined

-- eqTree23 tr1 tr2 == True
--- Задача 16 ----------------------------------------
eqTree23 :: (Ord a) => Tree23 a -> Tree23 a -> Bool
eqTree23 tree1 tree2 = buildTree tree1 == buildTree tree2

buildTree :: (Ord a) =>  Tree23 a -> [a]
buildTree tree = case tree of 
    Leaf value -> [value]
    Null23 -> []
    Fork2 left value right -> (buildTree left) ++ (buildTree right)
    Fork3 left value1 middle value2 right -> (buildTree left) ++  (buildTree middle) ++ (buildTree right)

-- elemTree23 tr3 12 == True
-- elemTree23 tr3 13 == False 
--- Задача 17 ----------------------------------------
elemTree23 :: (Ord a) => Tree23 a -> a -> Bool
elemTree23 tree a = case tree of
    Leaf value -> value == a
    Null23 -> False
    Fork2 left value right -> 
        if a < value 
            then (elemTree23 left a) 
            else (elemTree23 right a)
    Fork3 left value1 middle value2 right -> 
        if a < value1 
            then (elemTree23 left a) 
            else if a < value2 
                then (elemTree23 middle a) 
                else (elemTree23 right a)


-- insTree23 tr4 10 == tr5
--- Задача 18 ----------------------------------------
insTree23 :: (Ord a) => Tree23 a -> a -> Tree23 a
insTree23  = undefined

-- isTerminal tr = True <=> якщо сини вузла tr - листки !!
isTerminal :: (Ord a) => Tree23 a -> Bool
isTerminal (Fork2 (Leaf _) _ _)     = True 
isTerminal (Fork3 (Leaf _) _ _ _ _) = True
isTerminal _                        = False

-- Результат вставки вузла в 2-3-дерево, 
--   корінь якого - вузол вида Fork2 або Fork3 є об`єкт із (Tree23 a, Maybe (a, Tree23 a))
--   : (a, Nothing) - результат вставки - одне 2-3-дерево a 
--   : (a, Just (w, b)) - результат вставки два 2-3-дерева a i b (w - найменше значення в b)
--  insert v tr - додає значення v в довільне дерево tr
insert :: (Ord a) => a -> Tree23 a -> (Tree23 a, Maybe (a, Tree23 a))
insert v tr | isTerminal tr = insTerm v tr
            | otherwise     = insFork v tr

-- insTerm v tr - додається значення v в дерево tr з конем - термінальний вузол 
insTerm :: (Ord a) => a -> Tree23 a -> (Tree23 a, Maybe (a, Tree23 a))
insTerm = undefined

-- insFork v tr - додає значення v в дерево tr з корнем - нетермінальний вузол 
insFork :: (Ord a) => a -> Tree23 a -> (Tree23 a, Maybe (a, Tree23 a))
insFork = undefined

---------------------Тестові дані 

---------------------- Графи -------
gr1, gr2, gr3:: Graph
gr1 = [[1,2,3],[2,3],[3,4],[4],[]]
gr2 = [[3,4],[0,3],[0,1,4],[2,4],[1]]
gr3 = [[1],[2],[3],[1],[0,3]]

---------------------- 2-3-дерева
tr1, tr2, tr3, tr4, tr5 :: Tree23 Int
tr1 =  Fork2 (Fork2 (Fork2 (Leaf 0) 1 (Leaf 1)) 
                     2
                    (Fork2 (Leaf 2) 3 (Leaf 3)))
              4
             (Fork2 (Fork2 (Leaf 4) 5 (Leaf 5)) 
                     6
                    (Fork2 (Leaf 6) 7 (Leaf 7)))
tr2 =  Fork3 (Fork2 (Leaf 0) 1 (Leaf 1))
              2
             (Fork3 (Leaf 2) 3 (Leaf 3) 4 (Leaf 4))
              5
             (Fork3 (Leaf 5) 6 (Leaf 6) 7 (Leaf 7))

tr3 = Fork3 (Fork2 (Leaf 2) 5 (Leaf 5))
            7
            (Fork3 (Leaf 7) 8 (Leaf 8) 12 (Leaf 12))
            16
            (Fork2 (Leaf 16) 19 (Leaf 19))

tr4 = Fork3 (Fork2 (Leaf 2) 5 (Leaf 5))
            7
            (Fork3 (Leaf 7) 8 (Leaf 8) 12 (Leaf 12))
            16
            (Fork3 (Leaf 16) 18 (Leaf 18) 19 (Leaf 19))

tr5 = Fork2 (Fork2 (Fork2 (Leaf 2) 5 (Leaf 5))
                    7
                   (Fork2 (Leaf 7) 8 (Leaf 8)) 
            )
            10
            (Fork2 (Fork2 (Leaf 10) 12 (Leaf 12))
                   16
                   (Fork3 (Leaf 16) 18 (Leaf 18) 19 (Leaf 19))
            )