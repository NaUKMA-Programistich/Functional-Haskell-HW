{-# OPTIONS_GHC -Wall #-}
module Dzhos09 where

import Text.ParserCombinators.Parsec
import Data.Char (isDigit)

data Term   =  Nmb Int         -- десяткове число без знаку
        | Var String       -- змінна, довільний ідентифікатор
        | App Term Term    -- операція застосування
        | Abs String Term  --  операція абстракції
        deriving (Show, Eq) 
type Contex = [(String,Term)]

-- Задача 1.a -----------------------------------------
addVar :: String -> [String] -> [String] 
addVar v [] = [v]
addVar v vs = if v /= (head vs) then (head vs) : (addVar (v) (tail vs)) else vs

-- Задача 1.b ----------------------------------------- 
delVar :: String -> [String] -> [String]
delVar _ [] = []
delVar v vs = if v /= (head vs) then (head vs) : (delVar (v) (tail vs)) else (tail vs)

-- Задача 1.c -----------------------------------------
unionV :: [String] -> [String] -> [String]
unionV [] vs2 = vs2
unionV vs1 vs2 = unionV (tail vs1) (addVar (head vs1) vs2)

-- Задача 1.d ----------------------------------------- 
freeVars :: Term -> [String]
freeVars term = case term of 
        (App app1 app2) -> unionV (freeVars app1) (freeVars app2)
        (Nmb nmb) -> []
        (Var var) -> [var]
        (Abs var abs) -> delVar var (freeVars abs)

-- Задача 2.a -----------------------------------------
deleteSyn :: String -> Contex -> Contex
deleteSyn _ [] = [] 
deleteSyn nm cnt = 
        if (nm) /= (fst (head cnt)) 
                then (head cnt):(deleteSyn (nm) (tail cnt))  
                else (deleteSyn (nm) (tail cnt))

-- Задача 2.b -----------------------------------------
iswfTerm :: Term -> Contex -> Bool
iswfTerm t cnt = filterTerm (allTerm) (cnt)
        where 
                allTerm = freeVars t
                filterTerm [] _ = True
                filterTerm (x:xs) cnt = if (elem x (map fst cnt)) then filterTerm xs cnt else False

-- Задача 2.c -----------------------------------------
iswfContex :: Contex -> Bool
iswfContex cnt = calculate cnt
        where 
        tmpCnt = cnt
        calculate cnt1 = 
                if null cnt1 
                        then True 
                        else if iswfTerm (snd (head cnt1)) tmpCnt
                                then calculate (tail cnt1)
                                else False

-- Задача 3.a -----------------------------------------
isNumber :: Term -> Bool
isNumber t = case t of
        (Abs var1 abs1) -> case abs1 of 
                (Abs var2 abs2) -> isNumberInternal (abs2) (var1) (var2)
                _ -> False
        _ -> False

isNumberInternal :: Term -> String -> String -> Bool
isNumberInternal t st0 st1 = case t of 
        (Var var1) -> var1 == st1
        (App app1 term) -> case app1 of 
                (Var var2) -> if var2 == st0 
                                then isNumberInternal (term) (st0) (st1)
                                else False
                _ -> False
        _ -> False


-- Задача 3.b -----------------------------------------
inNumber :: Term -> Term
inNumber t = case t of
        (Abs var1 abs1) -> case abs1 of 
                (Abs var2 abs2) -> Nmb (inNumberInternal abs2 var1 var2)
                _ -> Nmb (-1)
        _ -> Nmb (-1)


inNumberInternal :: Term -> String -> String -> Int
inNumberInternal t st0 st1 = case t of 
        (Var var1) -> if var1 == st1 then 0 else -1
        (App app1 term) -> case app1 of 
                (Var var2) -> if var2 == st0 
                                then (inNumberInternal (term) (st0) (st1)) + 1
                                else -1
                _ -> -1
        _ -> -1

-- Задача 3.c -----------------------------------------
compress ::  Term -> Term
compress t = 
        if isNumber t
                then inNumber t
                else case t of 
                        (Abs a b) -> Abs a (compress b)
                        (App a b) -> App (compress a) (compress b)
                        _ -> t

-- Задача 4 -----------------------------------------
reduce :: Term -> String -> Term -> Term
reduce t str term = case t of 
        (Var var) -> if var == str then term else t
        (Nmb nmb) -> (Nmb nmb)
        (App app1 app2) -> App (reduce app1 str term) (reduce app2 str term)
        (Abs abs1 abs2) -> if abs1 == str 
                then t 
                else if (elem abs1 (freeVars term)) 
                        then processAbsReduce abs1 abs2 term str
                        else Abs abs1 (reduce abs2 str term)

processAbsReduce :: String -> Term -> Term -> String -> Term
processAbsReduce abs1 abs2 term str = (Abs abs1Internal abs2Internal)
        where
                newVarInternal = (Var (newVar abs1Unical abs1))
                abs1Unical = (unionV (freeVars abs2) (freeVars term))
                abs1Internal = (newVar abs1Unical abs1)
                abs2Internal = (reduce (reduce abs2 abs1 newVarInternal) str term)

-- Задача 5 -----------------------------------------
evalStep :: Term -> Contex -> Maybe Term   
evalStep term ctx = if term == (evalStepInternal term ctx) 
        then Nothing 
        else Just (evalStepInternal term ctx) 

evalStepInternal :: Term -> Contex -> Term   
evalStepInternal term ctx = case term of
        (Nmb nmb) -> integerTerm nmb
        (Var var) -> if iswfTerm (Var var) ctx
                then (snd (head (filter (\x -> (fst x) == var) ctx)))
                else Var var
        (App (Abs abs1 abs2) app1) -> reduce (abs2) (abs1) (app1)
        (App app1 app2) -> if (evalStepInternal app1 ctx) == app1
                then App app1 (evalStepInternal app2 ctx)
                else App (evalStepInternal app1 ctx) app2
        (Abs abs1 abs2) -> Abs abs1 (evalStepInternal abs2 (deleteSyn abs1 ctx))

-- Задача 6 -----------------------------------------
eval :: Int -> Term -> Contex -> Maybe Term 
eval index term cnt = if index > 0 
        then (evalInternal index term cnt)
        else Nothing

evalInternal :: Int -> Term -> Contex -> Maybe Term
evalInternal index term cnt = case (evalStep term cnt) of
        Nothing -> Just (compress term)
        Just term1 -> eval (index - 1) term1 cnt

-- Задача 7 -----------------------------------------
parseTerm :: String -> Maybe Term 
parseTerm = undefined     

--------------------------------------------------------
-- integerTerm - з числа в вираз
integerTerm :: Int ->  Term
integerTerm n  = (Abs "s" (Abs "z" (buildTerm n))) 
  where buildTerm 0 = Var "z" 
        buildTerm j = (App (Var "s") (buildTerm (j-1)))  

--  New Name -- якщо імя dddname, де ddd-цифри і n-буква, то початкове імя - name 
-- якщо змінна ccc, то її нові імена 0ccc,...,9ccc,09ccc,...
-- цифри на початку - це створення нового імені (problem name capture)
newVar :: [String] -> String -> String
newVar fvs nm = (until (\n -> notElem n fvs) next) (next nm)   -- flip elem fvs
  where next n@(c:_)| c=='9'    = '0':n 
        next (c:cx) | isDigit c = (succ c):cx 
        next n      = '0':n

--------------------------------------------------------
-- Тестові приклади
term0, term0a, term1, term1a, term1b, term1c :: Term
term0 = Abs "s" (Abs "z" (App (Var "s") (App (Var "s") (Var "z")))) 
term0a = Abs "z" (App (Var "s") (App (Var "s") (Var "z")))
term1 = Abs "y" (App (Abs "x" (Abs "y" (App (Var "x") (Var "y")))) (Var "y"))
term1a = App (Abs "x" (Abs "y" (App (Var "x") (Var "y")))) (Var "y")
term1b = Abs "x" (Abs "y" (App (Var "x") (Var "y")))
term1c = Abs "y" (App (Var "x") (Var "y"))

term2, term2a, termAnd, termTest :: Term
term2 = App (App (Abs "f" (Abs "g" (Abs "x" (App (App (Var "f") (Var "x")) (App (Var "g") (Var "x"))))))
                 (Abs "x" (Abs "y" (Var "x")))
            ) 
            (Abs "x" (Abs "y" (Var "x")))
term2a = App (Var "x") (App (Abs "x" (Var "x")) (App (Abs "x" (Var "x")) (Var "z")))
termAnd = Abs "x" (Abs "y" (App (App  (Var "x") (Var "y")) (Var "false")))
termTest = Abs "x" (Abs "x" (Abs "y" (Var "y")))

cont1 :: Contex
cont1 = [("true",Abs "x" (Abs "y" (Var "x")))
        ,("false",Abs "x" (Abs "y" (Var "y")))
        ,("test",Abs "l" (Abs "m" (Abs "n" (App (App (Var "l") (Var "m")) (Var "n")))))
        ,("iszero",Abs "n" (App (App (Var "n") (Abs "x" (Var "false"))) (Var "true")))
        ,("plus",Abs "m" (Abs "n" (Abs "f" (Abs "x" (App (App (Var "n") (Var "f")) (App (App (Var "m") (Var "f")) (Var "x")))))))
        ,("mult",Abs "m" (Abs "n" (Abs "f" (App (Var "m") (App (Var "n") (Var "f"))))))
        ,("pred",Abs "n" (Abs "f" (Abs "x" (App (App (App (Var "n") (Abs "g" (Abs "h" (App (Var "h") (App (Var "g") (Var "f")))))) (Abs "u" (Var "x"))) (Abs "x" (Var "x"))))))
        ,("fixM",Abs "f" (App (Abs "x" (App (Var "f") (Abs "y" (App (App (Var "x") (Var "x")) (Var "y"))))) (Abs "x" (App (Var "f") (Abs "y" (App (App (Var "x") (Var "x")) (Var "y")))))))
        ,("sumR",Abs "r" (Abs "n" (App (App (App (Var "test") (App (Var "iszero") (Var "n"))) (Nmb 0)) (App (App (Var "plus") (Var "n")) (App (Var "r") (App (Var "pred") (Var "n")))))))
        ,("factR",Abs "fact" (Abs "n" (App (App (App (Var "test") (App (Var "iszero") (Var "n"))) (Nmb 1)) (App (App (Var "mult") (Var "n")) (App (Var "fact") (App (Var "pred") (Var "n")))))))
        ,("sum",App (Var "fixM") (Var "sumR"))
        ,("factor",App (Var "fixM") (Var "factR"))
        ]

termS2 :: String 
termS2 = "(\\f g x. f x (g x))   (\\x y .x) (\\x y .x)"