{-# OPTIONS_GHC -Wall #-}
module Dzhos08 where

import Data.List
import qualified Text.ParserCombinators.Parsec as P

data RE = Null   |
          Term Char |
          Seq RE RE |
          Alt RE RE |
          Rep RE    |
          Plus RE   |
          Opt RE
        deriving (Eq, Show)

type State = Int
data Label = C Char | Eps deriving (Eq, Ord, Show)
type Transition = (State, State, Label)
type Automation = (State, [State], [Transition])

type MetaState = [State]
type MetaTransition = (MetaState, MetaState, Label)

-- Задача 1 -----------------------------------------
simplify :: RE -> RE   
simplify re = case re of
  (Rep x) -> (Rep (simplify x))
  (Seq x y) -> (Seq (simplify x) (simplify y))
  (Alt x y) -> (Alt (simplify x) (simplify y))
  (Plus x) -> (Seq (simplify x) (Rep (simplify x)))
  (Opt x) -> (Alt (simplify x) Null)
  _ -> re

-- Задача 2 -----------------------------------------
isTerminal :: Automation -> State -> Bool 
isTerminal (state, states, transition) s = elem s states

isEssential :: Automation -> State -> Bool 
isEssential aut s = transitionCalculate || terminalCalculate
  where transitionCalculate = (compareTransitions (transitionsFrom aut s))
        terminalCalculate = (isTerminal aut s)
        compareTransitions [] = False
        compareTransitions ((state0, state1, C char) : _) = True  
        compareTransitions ((state0, state1, char) : tr) = compareTransitions tr

-- Задача 3 -----------------------------------------
transitionsFrom :: Automation -> State -> [Transition]
transitionsFrom (state, states, transitions) state0 = 
  filter (\(state', states', transitions') -> state' == state0) transitions

-- Задача 4 -----------------------------------------
labels :: [Transition] -> [Label]
labels transitions = nub (calculateLabels transitions)
  where calculateLabels [] = []
        calculateLabels ((state0, state1, Eps) : tr) = calculateLabels tr
        calculateLabels ((state0, state1, label) : tr) = label : calculateLabels tr

-- Задача 5 -----------------------------------------
acceptsDA :: Automation -> String -> Bool
acceptsDA (state, states, transition) [] = elem state states
acceptsDA (state, states, transition) (x:xs) =
  case transition' of 
    (Nothing) -> False
    (Just (state0, state1, label)) -> acceptsDA (state1, states, transition) xs
    where 
      transition' = (findTransition (transitionsFrom (state, states, transition) state) x)

findTransition :: [Transition] -> Char -> Maybe Transition
findTransition [] _ = Nothing
findTransition ((state0, state1, Eps) : tr) ch = Nothing
findTransition ((state0, state1, C char) : tr) ch = 
  if ch == char
    then Just (state0, state1, C char) 
    else (findTransition tr char)

-- Задача 6 -----------------------------------------
stStep  :: Automation -> State -> Label -> [State]
stStep (state, states, transition) st mc = removeDuplicates
  where filterTransition = filter (\(state0, state1, label) -> state0 == st && label == mc) transition
        mapState = map (\(state0, state1, label) -> state1) filterTransition
        removeDuplicates = nub mapState


setStep :: Automation -> [State] -> Label -> [State]
setStep (state, states, transition) sts mc = removeDuplicates
  where filterTransition = filter (\(state0, state1, label) -> elem state0 sts  && label == mc) transition
        mapState = map (\(state0, state1, label) -> state1) filterTransition
        removeDuplicates = nub mapState

setStepEps :: Automation -> [State] -> [State]
setStepEps aut sts = setStep aut sts Eps

closure :: Automation -> [State] -> [State]
closure naut ss = filterState calculateAllState
  where calculateAllState = (iterate (mapState naut) ss)
        filterState [] = []
        filterState (x:(y:ys)) = 
          if x == y 
            then x
            else filterState (y:ys)

mapState :: Automation -> [State] -> [State]
mapState a st = nub(st ++ step)
  where step = setStepEps a st

closureSimple :: Automation -> State -> [State]
closureSimple aut st = closure aut [st]

-- Задача 7 -----------------------------------------
accepts :: Automation -> String -> Bool
accepts (state, states, transition) str = filterStates states calculateNextStates
  where closureState = closureSimple (state, states, transition) state
        calculateNextStates = (nextAccepts (state, states, transition) closureState str)
        filterStates [] _ = False
        filterStates _ [] = False
        filterStates (x:xs) ys = 
          if elem x ys
            then True
            else filterStates xs ys

nextAccepts :: Automation -> [State] -> String -> [State]
nextAccepts aut states str = 
  if null str
    then states
    else nextAccepts aut closureState (tail str)
          where closureState = (closure aut (setStep aut states (C (head str))))
  


-- Задача 8 -----------------------------------------
makeNDA :: RE -> Automation
makeNDA re = (1, [2], sort transitionsAll)
  where (transitionsAll, _) = make (simplify re) 1 2 3

make :: RE -> Int -> Int -> Int -> ([Transition], Int) 
make = undefined

-- Задача 9 -----------------------------------------
parseReg :: String -> Maybe RE 
parseReg = undefined

-- Задача 10 -----------------------------------------
makeDA' :: Automation -> (MetaState, [MetaState], [MetaTransition])
makeDA' = undefined  

makeDA :: Automation -> Automation
makeDA  = undefined
-------------------------------------------------------
-- showRE - Функція може бути корисною при тестуванні
showRE :: RE -> String
showRE (Seq re re') = showRE re ++ showRE re'
showRE (Alt re re') = "(" ++ showRE re ++ "|" ++ showRE re' ++ ")"
showRE (Rep re)     = showRE' re ++ "*"
showRE (Plus re)    = showRE' re ++ "+"
showRE (Opt re)     =  showRE' re ++ "?"
showRE re           = showRE' re

showRE' :: RE -> String
showRE' Null      = ""
showRE' (Term c)  = [c]
showRE' (Alt re re') = showRE (Alt re re')
showRE' re        = "(" ++ showRE re ++ ")"

--------------------------------------------------------
-- Тестові приклади
reFigureS, re1S, re2S, re3S, re4S, re5S, re6S :: String
reFigureS = "(a|b)*c"
re1S = "(x|y)(1|2)"
re2S = "x'*"
re3S = "(ab|c)*"
re4S = "(a?)a"
re5S = "(ab)?d+"
re6S = "c?*"

reFigure, re1, re2, re3, re4, re5, re6 :: RE
reFigure = Seq (Rep (Alt (Term 'a') (Term 'b'))) (Term 'c')
re1 = Seq (Alt (Term 'x') (Term 'y')) (Alt (Term '1') (Term '2'))
re2 = Seq (Term 'x') (Rep (Term '\''))
re3 = Rep (Alt (Seq (Term 'a') (Term 'b')) (Term 'c'))
re4 = Seq (Opt(Term 'a')) (Term 'a')
re5 = Seq (Opt (Seq (Term 'a') (Term 'b'))) (Plus (Term 'd'))
re6 = Rep (Opt (Term 'c'))

ndaFigure, nda1, nda2, nda3, nda4, nda5, nda6, ndaTest :: Automation
daFigure, da1, da2, da3, da4, da5, da6 :: Automation
ndaFigure
  = (1,[2],[(1,3,Eps),(1,5,Eps),(3,4,Eps),(4,2,C 'c'),(5,7,Eps),
            (5,9,Eps),(6,3,Eps),(6,5,Eps),(7,8,C 'a'),(8,6,Eps),
            (9,10,C 'b'),(10,6,Eps)])
daFigure
  = (1,[2],[(1,1,C 'a'),(1,1,C 'b'),(1,2,C 'c')])

nda1 = (1,[2],[(1,5,Eps),(1,7,Eps),(3,4,Eps),(4,9,Eps),(4,11,Eps),
            (5,6,C 'x'),(6,3,Eps),(7,8,C 'y'),(8,3,Eps),(9,10,C '1'),
            (10,2,Eps),(11,12,C '2'),(12,2,Eps)])
da1 = (1,[3],
     [(1,2,C 'x'),(1,2,C 'y'),(2,3,C '1'),(2,3,C '2')])

nda2 = (1,[2],[(1,3,C 'x'),(3,4,Eps),(4,2,Eps),(4,5,Eps),(5,6,C '\''),
            (6,2,Eps),(6,5,Eps)])
da2 = (1,[2],
     [(1,2,C 'x'),(2,2,C '\'')])

nda3 = (1,[2],[(1,2,Eps),(1,3,Eps),(3,5,Eps),(3,7,Eps),(4,2,Eps),
            (4,3,Eps), (5,9,C 'a'),(6,4,Eps),(7,8,C 'c'),(8,4,Eps),
            (9,10,Eps),(10,6,C 'b')])
da3 = (1,[1],
     [(1,1,C 'c'),(1,2,C 'a'),(2,1,C 'b')])

nda4 = (1,[2],[(1,5,Eps),(1,7,Eps),(3,4,Eps),(4,2,C 'a'),(5,6,C 'a'),
            (6,3,Eps),(7,8,Eps),(8,3,Eps)])
da4 = (1,[2,3],[(1,2,C 'a'),(2,3,C 'a')])

nda5 = (1,[2],[(1,5,Eps),(1,7,Eps),(3,4,Eps),(4,11,C 'd'),(5,9,C 'a'),
            (6,3,Eps),(7,8,Eps),(8,3,Eps),(9,10,Eps),(10,6,C 'b'),
            (11,12,Eps),(12,2,Eps),(12,13,Eps),(13,14,C 'd'),
            (14,2,Eps),(14,13,Eps)])
da5 = (1,[2],[(1,2,C 'd'),(1,3,C 'a'),(2,2,C 'd'),(3,4,C 'b'),
            (4,2,C 'd')])

nda6 = (1,[2], [(1,2,Eps),(1,3,Eps),(3,5,Eps),(5,6, C 'c'), (6,4,Eps), 
                (4,2,Eps), (3,7,Eps), (7,8,Eps), (8,4,Eps), (4,3,Eps)]) 
da6 = (1,[1], [(1,1, C 'c')])

ndaTest = (1, [1], [(1,2, C 'a'), (1,4, Eps), (1,3, C 'b'), (2,3, Eps),
              (3,5, Eps), (3,4, C 'a'), (4,4, Eps), (4,1, Eps), (5,2, Eps), (5,4,Eps)] )
