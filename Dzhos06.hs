{-# OPTIONS_GHC -Wall #-}
module Dzhos06 where

import Data.Char(isUpper)
import Data.List

type Grammar    = [Production]         -- КВ-граматика
type Production = (Char,String)        -- Правило виводу
type Predict    = [(Char,String)]      -- Прогнозуюча таблиця
type Control    = [((Char,Char),Int)]  -- Управляюча таблиця 

-- Задача 1 ------------------------------------
-- addOne "(+-" 'd' == "(+-d"
-- addOne "(+-" '+' == "(+-"
addOne :: String -> Char -> String  
addOne st c = 
       if elem c st 
              then st
              else st ++ [c]

-- addAll "(+-"  "d+d" == "(+-d"
addAll :: String -> String -> String 
addAll st wd = foldl addOne st wd

-- addWithout "(+-" "d$" == "(+-d"
addWithout :: String -> String -> String 
addWithout st wd = filter(\x -> x /= '$') (addAll st wd)

-- inter "acd" "cde" == "cd"
-- inter "$)" "*+-" == ""
inter :: String -> String -> String 
inter st1 st2 = intersect st1 st2 

-- Задача 2 ------------------------------------
-- tkPredict [('E',"(d"), ('F',"(d"), ('T',"(d")] 'F' = “(d”
-- tkPredict [('E',"(d"), ('T',"(d")] F'
tkPredict :: Predict -> Char -> String 
tkPredict pt n = 
       if null pt 
              then []
              else if fst (head pt) == n 
                     then snd (head pt)
                     else tkPredict (tail pt) n

-- upPredict [('E',"(d"), ('T',"(d")]'T' "$d" == [('E',"(d"), ('T',"$d")]
-- upPredict [('E',"(d"), ('T',"(d")] 'F' "$d" == [('E',"(d"), ('F',"$d"), ('T',"(d")]
upPredict :: Predict -> Char -> String -> Predict 
upPredict pt n st = 
       if upExists pt n 
              then map(\(x, y) -> if (x == n) then (x, st) else (x, y)) pt
              else sort(pt ++ [(n,st)])

upExists :: Predict -> Char -> Bool
upExists pt n = elem n (map(\x -> fst x) pt)

-- Задача 3 ------------------------------------
parse ::  Grammar -> Control -> String -> Maybe [Int]
parse gr ctl word = undefined

step :: Grammar -> Control -> 
       (String, String, Maybe [Int]) -> (String, String, Maybe [Int])
step = undefined

-- Задача 4 ------------------------------------
-- first [('S',"(d"), ('V',"$+-")] "VVS" == "(+-d"
-- first [('S',"(d"), ('V',"$+-")] "VV" == "$+-"
-- first [('S',"(d"), ('V',"$+-")] "+V" == "+"
first :: Predict -> String -> String
first _ "" = "$"
first pFst (x:xs) = 
       if not (isUpper x) 
              then [x]
              else if null xs 
                     then result
                     else if elem '$' result
                            then sort final
                            else sort result
                            where 
                                   result = (tkPredict pFst x) 
                                   final = (union (delete '$' result) (first pFst xs))

-- Задача 5 ------------------------------------
buildingControl :: Grammar -> Predict -> Predict -> Control 
buildingControl = undefined

-- Задача 6 ------------------------------------
testingLL1 :: Grammar -> Predict -> Predict -> Bool
testingLL1 = undefined

fromGrammar :: Grammar ->  [(Char,[String])]
fromGrammar = undefined

testFst :: [String] -> Bool
testFst = undefined

testFollow :: String -> [String] -> Bool
testFollow = undefined

-- Задача 7 ------------------------------------
-- buildFst gr0 = [('A',"ab"),('S',"ab")]
-- buildFst gr1 = [('S',"(d"),('T',"(d"),('V',"$+-")]
buildFst :: Grammar -> Predict 
buildFst gr = undefined

evalFst :: Grammar -> Predict -> Predict 
evalFst gr pFst = undefined

extandFst :: Predict -> Production -> Predict 
extandFst pFst (n, rul)= undefined

-- Задача 8 ------------------------------------
buildNxt :: Grammar -> Predict -> Predict 
buildNxt = undefined

nontermTails :: Grammar -> [(Char,String)] 
nontermTails = undefined

evalNxt :: [(Char,String)] -> Predict -> Predict -> Predict
evalNxt = undefined

extandNxtOne :: Predict -> Char -> Predict -> String -> Predict
extandNxtOne = undefined

---------------------Тестові дані ---------------------------
 
gr0, gr1, gr2, gr3, gr4, gr5:: Grammar
--  LL(1)-граматики
gr0 = [('S',"aAS"),('S',"b"), ('A',"a"), ('A',"bSA")]  
gr1 = [('S',"TV"),('T',"d"),('T',"(S)"),('V',"+TV"),('V',"-TV"),('V',"")]  
gr2 = [('E',"TU"),('U',""),('U',"+TU"),('U',"-TU"),
       ('T',"FV"),('V',""),('V',"*FV"),('V',"%FV"),('V',"/FV"),
       ('F',"d"),('F',"(E)")] 
-- не LL(1)-граматики
gr3 = [('S',"aAS"), ('S',"a"),('A',"SbA"),('A',"ba"),('S',"")]
gr4 = [('E',"E+T"),('E',"T"), ('T',"T*F"), ('T',"F"), ('F',"d"),('F',"(E)") ]   
gr5 = [('E',"E+T"), ('E',"E-T"),('E',"T"), 
       ('T',"T*F"), ('T',"T%F"), ('T',"T/F"), ('T',"F"), 
       ('F',"d"),('F',"(E)") ]

-- прогнозуючі таблиці початкових терміналів Fst
pFst0, pFst1, pFst2, pFst3, pFst4, pFst5 :: Predict
pFst0 = [('A',"ab"),('S',"ab")]
pFst1 = [('S',"(d"),('T',"(d"),('V',"$+-")]
pFst2 = [('E',"(d"),('F',"(d"),('T',"(d"),('U',"$+-"),('V',"$%*/")]
pFst3 = [('A',"ab"),('S',"$a")]
pFst4 = [('E',"(d"),('F',"(d"),('T',"(d")]
pFst5 = [('E',"(d"),('F',"(d"),('T',"(d")]

-- прогнозуючі таблиці наступних терміналів Nxt
pNxt0, pNxt1, pNxt2, pNxt3, pNxt4, pNxt5 :: Predict
pNxt0 = [('A',"ab"),('S',"$ab")]
pNxt1 = [('S',"$)"),('T',"$)+-"),('V',"$)")]
pNxt2 = [('E',"$)"),('F',"$%)*+-/"),('T',"$)+-"),('U',"$)"),('V',"$)+-")]
pNxt3 = [('A',"$ab"),('S',"$b")]
pNxt4 = [('E',"$)+"),('F',"$)*+"),('T',"$)*+")]
pNxt5 = [('E',"$)+-"),('F',"$%)*+-/"),('T',"$%)*+-/")]   

-- управляючі таблиці 
ctl0, ctl1, ctl2 :: Control 
ctl0 = [(('A','a'),2),(('A','b'),3),(('S','a'),0),(('S','b'),1)]
ctl1 = [(('S','('),0),(('S','d'),0),(('T','('),2),(('T','d'),1),
        (('V','$'),5),(('V',')'),5),(('V','+'),3),(('V','-'),4)]
ctl2 = [(('E','('),0),(('E','d'),0),(('F','('),10),(('F','d'),9),
        (('T','('),4),(('T','d'),4),(('U','$'),1),(('U',')'),1),
        (('U','+'),2),(('U','-'),3),(('V','$'),5),(('V','%'),7),
        (('V',')'),5),(('V','*'),6),(('V','+'),5),(('V','-'),5),(('V','/'),8)]

