{-# OPTIONS_GHC -Wall #-}
module Dzhos02 where

-- Задача 1 -----------------------------------------
sumFl :: [Integer] -> Integer
sumFl xs = foldl (+) 0 xs

-- Задача 2 ----------------------------------------- 
productFr :: [Integer] -> Integer
productFr xs = foldr (*) 1 xs

-- Задача 3 -----------------------------------------
concatFr :: [Int] -> [Int] -> [Int]
concatFr xs ys  = foldr (:) ys xs

-- Задача 4 -----------------------------------------
insert :: [Int] -> Int -> [Int]
insert xs v = 
  if null xs 
    then [v] 
    else if v > head xs 
      then head xs : insert (tail xs) v
      else v : xs

sortInsert :: [Int] -> [Int]
sortInsert  = foldl insert []

-- Задача 5 -----------------------------------------
find ::(Int -> Bool) -> [Int] -> Int -> [Int] 
find x xs index = 
  if null xs 
    then []
    else if x (head xs)
      then index : (find x (tail xs) (index + 1))
      else find x (tail xs) (index + 1)  

findIndices ::(Int -> Bool) -> [Int] -> [Int] 
findIndices x xs = find x xs 0

-- Задача 6 -----------------------------------------
allReverse :: [String] -> [String]
allReverse xs = map reverse (reverse xs)

-- Задача 7  -----------------------------------------
isDigit :: Char -> Bool
isDigit x = elem x "123456789"

noDigits :: String -> String
noDigits xs = filter (not . isDigit) xs

-- Задача 8 ------------------------------------------
cntGood :: [Int -> Bool] -> Int -> Int
cntGood ps v = length (filter (\x -> x v) ps)

-- Задача 9 ------------------------------------------
-- pas :: Integer -> Integer -> Integer
-- pas x y = 
--   if x == 1  
--     then 1
--     else 
--       if x == y
--         then 1
--         else pas (x - 1) (y - 1) + pas x (y - 1)

-- pasNumber :: Integer -> [Integer]
-- pasNumber y = map (\x -> pas x y) [1..y]

pasNext :: [Integer] -> [Integer]
pasNext xs = zipWith (+) ([0] ++ xs) (xs ++ [0])
-- pasNext xs = pasNumber (toInteger (length xs) + 1)

trianglePas :: [[Integer]]
trianglePas = iterate (\x -> pasNext x) [1]

-- Задача 10 -----------------------------------------
factorialsM :: [Integer]
factorialsM = 1 : zipWith (\x y -> x * y) factorialsM [2..]

