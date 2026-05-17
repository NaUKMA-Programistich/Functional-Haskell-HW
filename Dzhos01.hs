{-# OPTIONS_GHC -Wall #-}
module Dzhos01 where

-- Задача 1 -----------------------------------------
power3 :: [Integer]
power3 = [x ^ 3 | x <- [1..]]

-- Задача 2 -----------------------------------------
toPower3 :: [Integer]
toPower3 = [3 ^ x | x <- [1..]]

-- Задача 3 -----------------------------------------
sumPower3 :: Integer -> Integer
sumPower3 xs = sum(take (fromIntegral xs) toPower3)

-- Задача 4 -----------------------------------------
sumPower :: Integer -> Integer -> Integer
sumPower m n = sum([x | y <- [1..n], let x = m ^ y])

-- Задача 5 -----------------------------------------
-- Обраховуємо скільки елементів у масиві менше ніж задане число
lessList :: [Int] -> Int -> Int
lessList xs x = 
  if null xs 
    then 0
    else 
      if head xs < x 
        then (lessList (tail xs) x) + 1
        else lessList (tail xs) x

lessMe :: [Int] -> [Int]
lessMe xs = [lessList xs x | x <- xs]

-- Задача 6 -----------------------------------------
hailstone :: Int -> Int
hailstone x = 
  if (x `mod` 2 == 0)
    then x `div` 2
    else x * 3 + 1

-- Задача 7 -----------------------------------------
hailSeq :: Int -> [Int]
hailSeq x = 
  if (x == 1) 
    then [1]
    else x : hailSeq (hailstone x )

-- Задача 8 -----------------------------------------
allHailSeq :: [[Int]]
allHailSeq = [hailSeq x | x <- [1..]]

-- Задача 9 -----------------------------------------
sizeList :: [Int] -> Int
sizeList xs = 
  if null xs 
    then 0
  else sizeList (tail xs) + 1

firstHailSeq :: Int -> Int
firstHailSeq x = head ([head y | y <- allHailSeq, sizeList y == x])
