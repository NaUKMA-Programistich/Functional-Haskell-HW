{-# OPTIONS_GHC -Wall #-}
module Dzhos05 where

import Data.List(nub,sort)

-- машина Тюрінга
data Going = No | Lt | Rt deriving (Show,Eq,Ord)
type Table = [((Int,Char),(Int,Char,Going))]
type Machine = (Int, Table)
type Config = (String,(Int,Char), String, Int)

-- опис складної машини Тюрінга 
-- L | R | P Char | G  базові машини
data Complex = Join [Complex] 
             | While Char Complex 
             | If Char Complex Complex 
             | P Char 
             | L | R | G 
             deriving (Show, Eq)

-- Задача 1.a -----------------------------------------
alphabet :: Table -> [Char]
alphabet table = nub(sort(map(\x -> snd(fst(x))) table))

-- Задача 1.b ----------------------------------------- 
states :: Machine -> [Int]
states (_,table) = filter(\y -> not (y == 0)) (nub(sort(map(\x -> fst(fst(x))) table)))

-- Задача 2 -----------------------------------------
iswfMachine :: Machine -> Bool
iswfMachine (i, table) =  isIndex i xs &&
                          isIndexMoreZero xs &&
                          isPair (alphabet table) xs (length table) &&
                          isUnique table
                    where 
                        xs = (states (i, table))

isIndex :: Int -> [Int] -> Bool
isIndex i xs = maximum xs == i

isIndexMoreZero :: [Int] -> Bool
isIndexMoreZero xs = filter(\x -> x > 0) xs == xs

isPair :: [Char] -> [Int] -> Int -> Bool
isPair xs ys i = length(xs) * length(ys) == i

isUnique :: Table -> Bool
isUnique table = length(table0) == length(nub table0)
                    -- ((Int,Char),(Int,Char,Going))
              where table0 = filter(\((_, _),(x, _, _)) -> x /= 0) table

initCon :: Machine -> String -> Config 
-- будує початкову конфігурацію за машиною і вхідним рядком 
initCon (is,_) ""     = ("", (is,' '), "", 0)
initCon (is,_) (c:cx) = ("", (is, c), cx, 0)

-- Задача 3.a -----------------------------------------
isFinal ::  Int -> Config -> Bool
isFinal index (_, (_, _), _, x)= index == x

-- Задача 3.b -----------------------------------------
-- [((1,'a'),(0,'b',No)), ((1,'b'),(1,'b',Rt)), ((1,'c'),(1,'c',Rt)), ((1,' '),(1,' ',Rt))]
-- ("",(1,'b'),"cbca",0)
-- ("b",(1,'c'),"bca",1)
-- ("bc",(1,'b'),"ca",2)
-- ("bcb",(1,'c'),"a",3)
-- ("bcbc",(1,'a'),"",4)
-- ("bcbc",(0,'b'),"",5)
stepM :: Machine -> Config -> Config
stepM (_, table) (str1 ,(x, y), str2, a) = (str1New, (x1, y2), str2New, a + 1)
            where
            (x1, y1, go) = findStep table (x,y)
            str1New = case go of 
                        No -> str1
                        Lt -> if null str1 then "" else init str1
                        Rt -> str1 ++ [y1]
            str2New = case go of 
                        No -> str2
                        Lt -> y1 : str2
                        Rt -> if null str2 then "" else tail str2
            y2 = case go of 
                        No -> y1
                        Lt -> if null str1 then ' ' else last str1
                        Rt -> if null str2 then ' ' else head str2

findStep :: Table -> (Int, Char) -> (Int,Char,Going)
findStep table (x, y) = snd(head(filter(\((a, b), (_, _, _)) -> a == x && b == y) table))

-- Задача 4 -----------------------------------------
eval :: Machine -> Int -> String -> Maybe String
eval machine index str = case config of 
                          Nothing -> Nothing
                          Just (str1, (_, y), str2, _) -> Just (str1 ++ [y] ++ str2)
                  where 
                    start = initCon machine str
                    config = evalInternal machine index start

evalInternal :: Machine -> Int -> Config -> Maybe Config
evalInternal machine index config =
                if count == index && state == 0 
                  then Just config
                  else
                    if count == index && state /= 0 
                      then Nothing 
                      else evalInternal machine index (stepM machine config)
                where
                  (_, (state, _), _, count) = config

-- Задача 5.a -----------------------------------------
renum :: Int -> Machine -> Machine   
renum index (x, table)= (x + index, map(\((a, b),(c, d, e)) -> ((if a == 0 then a else a + index, b),(if c == 0 then c else c + index, d, e))) table)

-- Задача 5.b -----------------------------------------
connect :: Int -> Table -> Table
connect index table = map(\((a, b),(c, d, e)) -> ((a, b),(if c == 0 then index else c + index, d, e))) table

-- Задача 6.a -----------------------------------------
seqJoin :: Machine -> Machine -> Machine 
seqJoin machine1 machine2 = (index2 + index1, table2 ++ table1)
  where 
    (index2, table2) = machine2
    (index1, _) = machine1
    table1 = connect index2 (snd(renum index2 machine1))

-- Задача 6.b -----------------------------------------
-- mainT = (5,
--   [((1,' '),(0,'|',No)),((1,'#'),(0,'|',No)),((1,'|'),(0,'|',No))
--   ,((2,' '),(3,' ',Rt)),((2,'#'),(3,'#',Rt)),((2,'|'),(3,'|',Rt))
--   ,((3,' '),(1,' ',No)),((3,'#'),(1,'#',No)),((3,'|'),(2,'|',No))
--   ,((4,' '),(3,' ',Rt)),((4,'#'),(3,'#',Rt)),((4,'|'),(3,'|',Rt))
--   ,((5,' '),(4,' ',No)),((5,'#'),(4,' ',No)),((5,'|'),(4,' ',No))])
-- putW = (1,[((1,' '),(0,' ',No)),((1,'#'),(0,' ',No)),((1,'|'),(0,' ',No))])
-- additionMT = (7,
--   [((1,' '),(0,' ',No)),((1,'#'),(0,' ',No)),((1,'|'),(0,' ',No)) ((1,' '),(0,' ',No)),((1,'#'),(0,' ',No)),((1,'|'),(0,' ',No))
--   ,((2,' '),(0,'|',No)),((2,'#'),(0,'|',No)),((2,'|'),(0,'|',No)) ((2,' '),(0,'|',No)),((2,'#'),(0,'|',No)),((2,'|'),(0,'|',No))
--   ,((3,' '),(4,' ',Rt)),((3,'#'),(4,'#',Rt)),((3,'|'),(4,'|',Rt)) ((3,' '),(4,' ',Rt)),((3,'#'),(4,'#',Rt)),((3,'|'),(4,'|',Rt))
--   ,((4,' '),(2,' ',No)),((4,'#'),(2,'#',No)),((4,'|'),(3,'|',No)) ((4,' '),(2,' ',No)),((4,'#'),(2,'#',No)),((4,'|'),(3,'|',No))
--   ,((5,' '),(4,' ',Rt)),((5,'#'),(4,'#',Rt)),((5,'|'),(4,'|',Rt)) ((5,' '),(4,' ',Rt)),((5,'#'),(4,'#',Rt)),((5,'|'),(4,'|',Rt))
--   ,((6,' '),(5,' ',No)),((6,'#'),(5,' ',No)),((6,'|'),(5,' ',No)) ((6,' '),(5,' ',No)),((6,'#'),(5,' ',No)),((6,'|'),(5,' ',No))
--   ,((7,' '),(1,' ',No)),((7,'#'),(1,'#',No)),((7,'|'),(6,'|',No))]) 

ifJoin :: Char -> String -> Machine -> Machine -> Machine
ifJoin char str machine1 machine2 = (index, result)
  where 
    (index2, table2) = machine2
    (index1, table1) = renum index2 machine1
    index = index1 + 1
    table3 = map(\x -> ((index, x), ((if x == char then index1 else index2), x, No))) str
    result = sort(table3 ++ table2 ++ table1)


-- Задача 6.c -----------------------------------------
-- (3,[((1,' '),(2,' ',Rt)),((1,'#'),(2,'#',Rt)),((1,'|'),(2,'|',Rt)),((2,' '),(0,' ',No)),((2,'#'),(0,'#',No)),((2,'|'),(1,'|',No))])
-- (2,[((1,' '),(2,' ',Rt)),((1,'#'),(2,'#',Rt)),((1,'|'),(2,'|',Rt)),((2,' '),(0,' ',No)),((2,'#'),(0,'#',No)),((2,'|'),(1,'|',No))])
cycleJoin :: Char -> String -> Machine -> Machine 
cycleJoin char str machine = (index + 1, result)
  where 
    (index, table) = machine
    tableNew = map(\x -> ((index + 1, x), ((if x == char then index else 0), x, No))) str
    result = sort(tableNew ++ connect (index + 1) table)


-- Задача 7 -----------------------------------------
build ::  String -> Complex -> Machine
build str complex = case complex of
  P char -> (1, map(\x -> ((1, x), (0, char, No))) str)
  G -> buildInternal str No
  R -> buildInternal str Rt
  L -> buildInternal str Lt
  While char complexe -> cycleJoin char str (build str complexe)
  If  char complexe1 complexe2 -> ifJoin char str (build str complexe1) (build str complexe2)
  Join complexes -> foldl(\x y -> seqJoin x (build str y)) (0, []) complexes

buildInternal :: String -> Going -> Machine
buildInternal str going = (1, map(\x -> ((1, x), (0, x, going))) str)

-- Задача 8.a-----------------------------------------
subtractAbs :: Complex
subtractAbs = undefined

-- Задача 8.b-----------------------------------------
subtraction :: Complex     
subtraction = undefined

--------------------------------------------------------
--  тестові дані 
-- приклади машин Тюрінга 
test1, test2 :: Machine 
-- алфавіт " abc": знаходить перший символ 'a' заміняє на 'b' і зупиняється  
test1 = (1, [((1,'a'),(0,'b',No)), ((1,'b'),(1,'b',Rt)), ((1,'c'),(1,'c',Rt)), ((1,' '),(1,' ',Rt))])
-- алфавіт " a": невизначена функція переходу в (1,'a') !!! 
test2 = (2,[((2,'a'),(2,'a',Rt)),((2,' '),(1,' ',Rt)),((1,' '),(0,' ',Rt))])

-- будуємо складну машину з найпростіших
-- будуємо машину, що обчислює додавання
-- найпростіші . алфавіт == " #|"
rht, putO, putW :: Machine 
rht  = (1, map (\c->((1,c),(0,c,Rt))) " #|")   -- переміщує вправо
putO = (1, map (\c->((1,c),(0,'|',No))) " #|") -- записує символ '|'
putW = (1, map (\c->((1,c),(0,' ',No))) " #|") -- записує символ ' '

-- складніші машини 
rightO, rightM, main, additionM :: Machine 
rightO = cycleJoin '|' " #|" rht      -- проходить вправо всі '|'
rightM = seqJoin rht rightO           -- вправо завжди і потім вправо всі '|' 
main   = seqJoin (seqJoin putW rightM) putO  -- додавання, коли x>0
additionM = ifJoin '|' " #|" main putW       -- додавання, коли x>=0 

-- приклади побудов машин Тюрінга (обєкти типу Complex)
right, left, copy, addition :: Complex 
-- вправо завжди і потім вправо всі '|'
right = Join [R,While '|' R]
-- вліво завжди і потім вліво всі '|'  
left  = Join [L,While '|' L] 
-- додавання x+y 
addition = If '|' (Join [P ' ',right,P '|']) (P ' ')  
-- копіювання *|.x.| |.y.| ==> *|.x.| |.y+x.| 
copy = Join [While '|' (Join [P ' ',right,right,P '|',left,left,P '|',R])
            ,Join [left,R]
            ]

rightOT, rightMT, mainT, additionMT :: Machine 
rightOT = (2,
  [((1,' '),(2,' ',Rt)),((1,'#'),(2,'#',Rt)),((1,'|'),(2,'|',Rt))
  ,((2,' '),(0,' ',No)),((2,'#'),(0,'#',No)),((2,'|'),(1,'|',No))])
rightMT = (3,
  [((1,' '),(2,' ',Rt)),((1,'#'),(2,'#',Rt)),((1,'|'),(2,'|',Rt))
  ,((2,' '),(0,' ',No)),((2,'#'),(0,'#',No)),((2,'|'),(1,'|',No))
  ,((3,' '),(2,' ',Rt)),((3,'#'),(2,'#',Rt)),((3,'|'),(2,'|',Rt))])
mainT = (5,
  [((1,' '),(0,'|',No)),((1,'#'),(0,'|',No)),((1,'|'),(0,'|',No))
  ,((2,' '),(3,' ',Rt)),((2,'#'),(3,'#',Rt)),((2,'|'),(3,'|',Rt))
  ,((3,' '),(1,' ',No)),((3,'#'),(1,'#',No)),((3,'|'),(2,'|',No))
  ,((4,' '),(3,' ',Rt)),((4,'#'),(3,'#',Rt)),((4,'|'),(3,'|',Rt))
  ,((5,' '),(4,' ',No)),((5,'#'),(4,' ',No)),((5,'|'),(4,' ',No))])  
additionMT = (7,
  [((1,' '),(0,' ',No)),((1,'#'),(0,' ',No)),((1,'|'),(0,' ',No))
  ,((2,' '),(0,'|',No)),((2,'#'),(0,'|',No)),((2,'|'),(0,'|',No))
  ,((3,' '),(4,' ',Rt)),((3,'#'),(4,'#',Rt)),((3,'|'),(4,'|',Rt))
  ,((4,' '),(2,' ',No)),((4,'#'),(2,'#',No)),((4,'|'),(3,'|',No))
  ,((5,' '),(4,' ',Rt)),((5,'#'),(4,'#',Rt)),((5,'|'),(4,'|',Rt))
  ,((6,' '),(5,' ',No)),((6,'#'),(5,' ',No)),((6,'|'),(5,' ',No))
  ,((7,' '),(1,' ',No)),((7,'#'),(1,'#',No)),((7,'|'),(6,'|',No))])