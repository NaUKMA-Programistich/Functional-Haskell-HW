{-# OPTIONS_GHC -Wall #-}
module Dzhos07 where

data BinTreeM a = EmptyM 
               | NodeM a Int (BinTreeM a) (BinTreeM a)
                  deriving (Show, Eq) 
-- B-дерево порядка t (NodeB kl tl) =>  
--      t-1 <= length kl <= 2*t-1  &&  t <= length tl <= 2*t
data Btree a =  NodeB [a] [Btree a]  deriving (Show, Eq)
-- головні характеристики B-дерево  (BInform heigth min max)
data BInform a = BInform {hB::Int, minB::a, maxB::a} deriving (Show, Eq)

-- Задача 1 ------------------------------------
isSearch :: (Ord a) => BinTreeM a -> Bool
isSearch EmptyM = True
isSearch (NodeM a x l r) = (isSearch l) && (isSearch r) && (checkIndex a l r) && (x > 0)

checkIndex :: (Ord a) => a -> BinTreeM a -> BinTreeM a -> Bool
checkIndex a l r = (checkLeft a l) && (checkRight a r)

checkLeft :: (Ord a) => a -> BinTreeM a -> Bool
checkLeft a l = (l == EmptyM) || (a > (getTop l))

checkRight :: (Ord a) => a -> BinTreeM a -> Bool
checkRight a r = (r == EmptyM) || (a < (getTop r))

getTop :: BinTreeM a -> a
getTop (NodeM a _ _ _) = a

-- Задача 2 ------------------------------------
elemSearch :: (Ord a) => BinTreeM a -> a -> Bool
elemSearch EmptyM _ = False
elemSearch (NodeM a _ l r) b = 
   if (a == b) 
      then True
      else 
         if (a > b) 
            then (elemSearch l b)
            else (elemSearch r b)

-- Задача 3 ------------------------------------
insSearch :: (Ord a) => BinTreeM a -> a -> BinTreeM a 
insSearch EmptyM b = NodeM b 1 EmptyM EmptyM
insSearch (NodeM a x l r) b = 
   if (a == b) 
      then (NodeM a (x + 1) l r)
      else 
         if (a > b) 
            then (NodeM a x (insSearch l b) r)
            else (NodeM a x l (insSearch r b))

-- Задача 4 ------------------------------------
delSearch :: (Ord a) => BinTreeM a -> a -> BinTreeM a 
delSearch EmptyM _ = EmptyM
delSearch (NodeM a x l r) b = 
   if (a == b) 
      then 
         if (x > 1) 
            then (NodeM a (x - 1) l r)
            else 
               if (l == EmptyM) 
                  then r
                  else 
                     if (r == EmptyM) 
                        then l
                        else (NodeM (getMax l) 1 (delSearch l (getMax l)) r)
      else 
         if (a > b) 
            then (NodeM a x (delSearch l b) r)
            else (NodeM a x l (delSearch r b))

getMax :: BinTreeM a -> a
getMax (NodeM a _ EmptyM _) = a

-- Задача 5 ------------------------------------
sortList :: (Ord a) => [a] -> [a]
sortList l = buildList (foldl insSearch EmptyM l)

buildList :: (Ord a) => BinTreeM a -> [a]
buildList EmptyM = []
buildList (NodeM a x l r) = (buildList l) ++ (replicate x a) ++ (buildList r)

-- Задача 6 ------------------------------------
findBInform :: (Bounded a, Ord a) => Btree a ->  BInform a
findBInform tr = BInform (calculateH tr) (calculateMin tr) (calculateMax tr)

calculateMin :: (Bounded a, Ord a) => Btree a -> a
calculateMin (NodeB a []) = head a
calculateMin (NodeB _ (x:_)) = calculateMin x

calculateMax :: (Bounded a, Ord a) => Btree a -> a
calculateMax (NodeB a []) = last a
calculateMax (NodeB _ xs) = calculateMax (last xs)

calculateH :: (Bounded a, Ord a) => Btree a -> Int
calculateH tr = calculateH' tr 0

calculateH' :: (Bounded a, Ord a) => Btree a -> Int -> Int
calculateH' (NodeB _ []) x = x
calculateH' (NodeB _ xs) x = calculateH' (last xs) (x + 1)

-- Задача 7 ------------------------------------
isBtree  :: (Bounded a, Ord a) => Int -> Btree a -> Bool 
isBtree = undefined

-- Задача 8 ------------------------------------
eqBtree :: (Bounded a, Ord a) => Int -> Btree a -> Btree a -> Bool 
eqBtree _ tr1 tr2 = (sortList (btreeToList tr1)) == (sortList (btreeToList tr2))

btreeToList :: Btree a -> [a]
btreeToList (NodeB a []) = a
btreeToList (NodeB a xs) = a ++ (foldr (++) [] (map btreeToList xs))

-- Задача 9 ------------------------------------
elemBtree :: Ord a => Btree a -> a -> Bool
elemBtree (NodeB a []) x = elem x a
elemBtree (NodeB a b) x = if elem x a 
   then True
   else elemBtree (b !! (getIndex x a)) x

getIndex :: Ord a => a -> [a] -> Int
getIndex _ [] = 0
getIndex a (x:xs) = 
   if (a > x) 
      then 1 + (getIndex a xs)
      else 0

-- Задача 10 ------------------------------------
insBtree :: Ord a => Int -> Btree a -> a -> Btree a
insBtree = undefined

isFull :: Ord a => Int -> Btree a -> Bool
isFull = undefined

insertKey :: Ord a => a -> [a] -> [a]
insertKey = undefined

decomposeNodeB :: Ord a => a -> [a] -> [Btree a] -> 
                        ([a], [a], [Btree a], Btree a, [Btree a])
decomposeNodeB = undefined

splitAtB :: Ord a => Int -> Btree a -> (Btree a, a, Btree a)
splitAtB = undefined

---------------------Тестові дані - Дерева пошуку -------
bm :: BinTreeM Char
bm = NodeM  't' 2  
         (NodeM 'a' 1  EmptyM 
                  (NodeM 'e' 1 
                           (NodeM 'd' 2 EmptyM EmptyM)
                           (NodeM 'f' 1 EmptyM EmptyM)
                  )
            ) 
            (NodeM 'w' 2  EmptyM EmptyM)   

tBt1 :: Btree Char 
tBt1 = NodeB "L"
      [ NodeB "DG" 
         [ NodeB "AC" [], NodeB "EE" [], NodeB "HK" []
         ]
      , NodeB "PU" 
         [ NodeB "MM" [], NodeB "RS" [], NodeB "UW" []
         ]
      ]

tBt2 :: Btree Char 
tBt2 = NodeB "GP"
      [ NodeB "ACDEE" [], NodeB "HKLMM" [], NodeB "RSUUW" []
      ]

tBt5 :: Btree Char 
tBt5 = NodeB "GMPX"
      [ NodeB "ACDE" [] , NodeB "JK" [], NodeB "NO" []
      , NodeB "RSTUV" [], NodeB "YZ" []
      ]

tBt6 :: Btree Char 
tBt6 = NodeB "GMPX"
      [ NodeB "ABCDE" [], NodeB "JK" [], NodeB "NO" []
      , NodeB "RSTUV" [], NodeB "YZ" []
      ]

tBt7 :: Btree Char 
tBt7 = NodeB "GMPTX"
      [ NodeB "ABCDE" [], NodeB "JK" [], NodeB "NO" []
      , NodeB "QRS" [], NodeB "UV" [], NodeB "YZ" []
      ]

tBt8 :: Btree Char 
tBt8 = NodeB "P"
      [ NodeB "GM"
         [ NodeB "ABCDE" [], NodeB "JKL" [], NodeB "NO" []
         ]
      , NodeB "TX" 
         [ NodeB "QRS" [], NodeB "UV" [], NodeB "YZ" []
         ]
      ]

tBt9 :: Btree Char 
tBt9 = NodeB "P"
      [ NodeB "CGM"
         [ NodeB "AB" [], NodeB "DEF" []
         , NodeB "JKL" [], NodeB "NO" []
         ]
      , NodeB "TX" 
         [ NodeB "QRS" [], NodeB "UV" [], NodeB "YZ" []
         ]
      ]
