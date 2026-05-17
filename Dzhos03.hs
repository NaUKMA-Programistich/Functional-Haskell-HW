{-# OPTIONS_GHC -Wall #-}
module Dzhos03 where

type Grammar = [Production]
type Production = (Char,String)
-- Граматика - список продукцій.
--   нетермінал першої - початковий

-- Лівосторонній вивід - послідовність слів  [String] з іншого боку
--     послідовність номерів правил, які при цьому застосовувались [Int]
type DerivationS = [String] 
type DerivationR = [Int] 

forGrammar :: Grammar -> (Production -> Bool) -> Bool
forGrammar gr x = length (filter (\y -> not (x y)) gr) == 0

sampleCheck :: Char -> Grammar -> Bool
sampleCheck x gr = (x == fst (head gr)) && (x == head (snd (head gr)))

sampleNotCheck :: Char -> Grammar -> Bool
sampleNotCheck x gr = (x == fst (head gr)) && (x /= head (snd (head gr)))

-- Задача 1 -----------------------------------------
-- Нетермінали граматики починаються з великої літери
-- Немає правил виду (c, [c]) тобто A -> A
-- Всі правила різні
-- Термінали всі символи окрім маркера $
isGrammar :: Grammar -> Bool
isGrammar gr =
      if null gr 
            then True
      else 
            (forGrammar gr isBigLetterNoTerminal)
            && (forGrammar gr isNoSimpleProduction)
            && (forGrammar gr isTerminal)
            && allProductionAreDifferent gr

-- Production нетермінальний символ з великої літери
isBigLetterNoTerminal :: Production -> Bool
isBigLetterNoTerminal (x, _xs) = x >= 'A' && x <= 'Z'

-- Production немає правил виду (c, [c]) тобто A -> A
isNoSimpleProduction :: Production -> Bool
isNoSimpleProduction (x, xs) = 
      if null xs 
            then True
            else not (head xs == x && length xs == 1)

-- Термінали всі символи окрім маркера $ 
isTerminal :: Production -> Bool
isTerminal (_x, xs) = length (filter(\y -> y == '$') xs) == 0

-- Всі правила різні
allProductionAreDifferent :: Grammar -> Bool
allProductionAreDifferent (xs) = compareGrammar (head xs) (tail xs)

compareGrammar :: Production -> Grammar -> Bool
compareGrammar x xs = 
      if compareProductions x xs 
            then False
            else  if null xs 
                  then True
                  else compareGrammar (head xs) (tail xs)

compareProductions :: Production -> [Production] -> Bool
compareProductions x ys = any (\y -> compareProduction y x) ys

compareProduction :: Production -> Production -> Bool
compareProduction (x, xs) (y, ys) = x == y && xs == ys

-- Задача 2.a ---------------------------------------
allTerm :: Grammar -> String
allTerm xs = remove (filter (\x -> not (x >= 'A' && x <= 'Z')) (terminals xs))

terminals :: [Production] -> String
terminals xss = concatMap (\(_x, xs) -> xs) xss

remove :: String -> String
remove xs = if null xs 
      then []
      else duplicateInternal (tail xs) (head xs)

duplicateInternal :: String -> Char -> String
duplicateInternal xs x = 
      if null xs 
            then [x]
            else if notElem x xs
                  then x : duplicateInternal (tail xs) (head xs)
                  else duplicateInternal (tail xs) (head xs)

-- Задача 2.b ---------------------------------------
allNotT :: Grammar -> String
allNotT gr = remove (map (\xs -> fst (xs)) gr)

-- Задача 2.c ---------------------------------------
newMinN :: Grammar -> Char
newMinN gr = head (filter (\x -> notElem x (allNotT gr)) ['A'..'Z'])

-- Задача 3.a -----------------------------------------
buildGen :: Grammar -> String
buildGen = undefined

-- Задача 3.b -----------------------------------------
buildAcc :: Grammar -> String
buildAcc = undefined

-- Задача 3.c -----------------------------------------
reduce :: Grammar -> Grammar
reduce = undefined

-- Задача 4.a -----------------------------------------
findLeftR :: Grammar -> String
findLeftR gr = filterRight gr

filterRight :: Grammar -> String
filterRight gr = filter (\y -> (isLeftNotExist gr y)) (filterLeft gr)

filterLeft :: Grammar -> String
filterLeft gr = filter (\y -> (isLeftExist gr y)) (allNotT gr)

isLeftExist :: Grammar -> Char -> Bool
isLeftExist gr x =
      if null gr then False
      else 
            if (sampleCheck x gr)
                  then True
                  else isLeftExist (tail gr) x

isLeftNotExist :: Grammar -> Char -> Bool
isLeftNotExist gr x =
      if null gr then False
      else 
            if (sampleNotCheck x gr)
                  then True
                  else isLeftNotExist (tail gr) x

-- Задача 4.b -----------------------------------------
deleteLeftR :: Grammar -> Char -> Grammar
deleteLeftR gr x = (replaceInternal gr x (newMinN gr)) ++ [(newMinN gr, [])]

replaceInternal :: Grammar -> Char -> Char -> [Production]
replaceInternal gr x y =
      if null gr then []
      else 
            if (sampleCheck x gr)
                  then if (sampleNotCheck x gr)
                        then (fst (head gr), snd (head gr)) : replaceInternal (tail gr) x y
                        else (y, (tail (snd (head gr))) ++ [y]) : replaceInternal (tail gr) x y
                  else (fst (head gr), snd (head gr)) : replaceInternal (tail gr) x y

-- Задача 5.a -----------------------------------------
isFact :: Grammar -> Char -> Bool
isFact gr x = buildFact (filterByPreffix gr x)

filterByPreffix :: Grammar -> Char -> Grammar
filterByPreffix gr x = filter (\y -> (fst y) == x) gr

buildFact :: Grammar -> Bool
buildFact gr = 
      if null gr 
            then False
            else if (anyFact (tail gr) (head (snd (head gr))))
                  then True
                  else buildFact (tail gr)

anyFact :: Grammar -> Char -> Bool
anyFact gr x = any (\y -> head (snd y) == x) gr

-- Задача 5.b -----------------------------------------
deleteFact :: Char -> String -> Grammar -> Grammar
deleteFact x fact gr = (firstFact gr x fact) ++ (createFacts gr x (newMinN gr) fact)

firstFact:: Grammar -> Char -> String -> Grammar
firstFact gr x fact = [(x, fact ++ [newMinN gr])]

createFacts:: Grammar -> Char -> Char -> String -> Grammar
createFacts gr x y fact = 
      if null gr then []
            else if (createFactCheck gr x fact)
                  then (y, (removeFirsts fact (snd (head gr)))) : (createFacts (tail gr) x y fact)
                        else (fst (head gr), (snd (head gr))) : (createFacts (tail gr) x y fact)

createFactCheck:: Grammar -> Char -> String -> Bool
createFactCheck gr x fact = (x == fst (head gr)) && (equalsPref fact (snd (head gr)))

equalsPref:: String -> String -> Bool
equalsPref x y = (take (length x) y) == x

removeFirsts:: String -> String -> String
removeFirsts x y = removeFirstsInternal y (length x)

removeFirstsInternal:: String -> Int -> String
removeFirstsInternal x y = 
      if y <= 0
            then x
            else removeFirstsInternal (tail x) (y - 1)

-- Задача 6.a -----------------------------------------
isLeftDerivationS :: Grammar -> DerivationS -> Bool
isLeftDerivationS = undefined

-- Задача 6.b -----------------------------------------
isLeftDerivationR :: Grammar -> DerivationR -> Bool
isLeftDerivationR xs x = 
      if null x 
            then True
            else leftDerivationR xs x

leftDerivationR :: Grammar -> DerivationR -> Bool
leftDerivationR xs x = leftDerivationRInternal xs x [fst (head xs)] 

leftDerivationRInternal :: Grammar -> DerivationR -> String -> Bool
leftDerivationRInternal xs x y = 
      if null x 
            then calculateLeftDerivationR y
            else if checkHead xs x
                  then False
                  else if checkProduction xs x y
                        then leftDerivationRInternal xs (tail x) (resultProduct (xs !! (head x)) y)
                        else False 

checkHead :: Grammar -> DerivationR -> Bool
checkHead xs x = ((head x) < 0 || (head x) > length xs)

checkProduction :: Grammar -> DerivationR -> String -> Bool
checkProduction xs x y = elem (fst (xs !! (head x))) y && elem (fst (xs !! (head x))) ['A'..'Z']

calculateLeftDerivationR :: String -> Bool
calculateLeftDerivationR x = 
      if null x 
            then True
            else if elem (head x) ['A'..'Z']
                  then False
                  else calculateLeftDerivationR (tail x)

-- Задача 7 -----------------------------------------
fromLeftR :: Grammar -> DerivationR -> DerivationS
fromLeftR xs x = (firstLeftR xs) : (lastLeftR xs x)

firstLeftR :: Grammar -> String
firstLeftR xs = [fst (head xs)]

lastLeftR :: Grammar -> DerivationR -> [String]
lastLeftR xs x = lastLeftRInternal xs x [(fst (head xs))]

lastLeftRInternal :: Grammar -> DerivationR -> String -> DerivationS
lastLeftRInternal _ [] _ = []
lastLeftRInternal xs y x = 
      if null y 
            then []
            else (resultProductInternal xs y x) : (lastLeftRInternal xs (tail y) (resultProductInternal xs y x)) 

resultProductInternal :: Grammar -> DerivationR -> String -> String
resultProductInternal xs y x = resultProduct (xs !! (head y)) x

resultProduct :: Production -> String -> String
resultProduct xs x = (firstProduct xs x) ++ (secondProduct xs x) ++ (lastProduct xs x)

firstProduct:: Production -> String -> String
firstProduct xs x = take (calculateIndex xs x) x

secondProduct :: Production -> String -> String
secondProduct xs _x = snd xs

lastProduct :: Production -> String -> String
lastProduct xs x = removeFirstStr x ((calculateIndex xs x) + 1)

calculateIndex :: Production -> String -> Int
calculateIndex xs x = findFirstIndexStr x (fst xs)

findFirstIndexStr :: String -> Char -> Int
findFirstIndexStr xs x = 
      if null xs then -1
      else if (head xs) == x then 0
      else 1 + findFirstIndexStr (tail xs) x

removeFirstStr :: String -> Int -> String
removeFirstStr xs x = 
      if x == 0 then xs
      else removeFirstStr (tail xs) (x - 1)

--------------------------------------------------------
--  тестові дані 
gr0, gr1, gr1e, gr2 :: Grammar   
gr0 = [('S',"aAS"), ('S',"a"),('A',"SbA"),('A',"ba")]
gr1 = [ ('S',"aSa"), ('S',"bSd"), ('S',"c"), ('S',"aSb"), ('D',"aC") 
      , ('A',"cBd"), ('A',"aAd"),('B',"dAf"),('C',"cS"), ('C',"a")]
gr1e = [('S',"aAS"), ('S',"a"),('a',"SbA"),('A',"ba"),('S',"")]
gr2 = [('E',"E+T"),('E',"T"), ('T',"T*F"), ('T',"F"), ('F',"d"),('F',"(E)") ]   

gr0S, gr0Se :: [String]
gr0S = ["S", "aAS", "aSbAS", "aabAS", "aabbaS", "aabbaa"]
gr0Se = ["S", "aAS", "aSbAS", "aabAS", "aabbaS", "aabba"]

gr0R :: DerivationR
gr0R = [0, 2, 1, 3, 1]



