{-# OPTIONS_GHC -Wall #-}
module Dzhos10 where

-- розглядаємо лише цілі дані: скаляри  і масиви  
--------------------------------------------------------------------
type Id    = String
data Value = I Int | A [(Int, Int)]  deriving (Eq, Show)
data Op    = Add | Minus | Mul | Less | Equal | Index  deriving (Eq, Show)

data Exp = Const Int 
         | Var Id 
         | OpApp Op Exp Exp 
         | Cond Exp Exp Exp 
         | FunApp Id [Exp] 
         deriving (Eq, Show)

data Stmt = Assign Id Exp 
          | AssignA Id Exp Exp 
          | If Exp Stmt Stmt 
          | While Exp Stmt 
          | Call Id [Exp] 
          | Block [VarDef] [Stmt]
          deriving (Eq, Show)

data VarDef  =  Arr Id | Int Id deriving (Eq, Show)

type FunDef  =  (Id, ([VarDef], Exp))
-- функції повертають лише цілі скалярні дані, не використовують глобальні дані (чисті!!)
type ProcDef = (Id, ([VarDef], Stmt))
type Program = ([VarDef], [FunDef], [ProcDef])

type StateP  = [(Id, Value)]  -- стек даних

data Type    = At | It  deriving (Eq, Show)
type FunEnv  = [(Id,[Type])]
type ProcEnv = [(Id,[Type])]
type VarEnv  = [(Id,Type)]

-- Задача 1 ------------------------------------
updateValue :: Eq a => a -> b -> [(a,b)] -> [(a,b)]
updateValue a b [] = [(a, b)]
updateValue a b ((a1, b1):abs) = 
       if a == a1 
              then (a, b) : (abs) 
              else (a1, b1) : (updateValue a b abs)

-- Задача 2 ------------------------------------
updateArray :: Value -> Value -> Value -> Value
updateArray a v1 v2 = case a of 
       A array -> case v1 of 
              I i -> case v2 of 
                     I j -> A (updateValue i j array)
                     _ -> error "second variable not Int"
              _ -> error "first variable not Int"
       _ -> error "array variable not Array"

-- Задача 3 ------------------------------------
applyOp :: Op -> Value -> Value -> Value 
applyOp op v1 v2 = case op of
       Add -> case v1 of 
              I i -> case v2 of 
                     I j -> (I (i + j))
                     _ -> error "second variable not Int"
              _ -> error "first variable not Int"
       Minus -> case v1 of 
              I i -> case v2 of 
                     I j -> (I (i - j))
                     _ -> error "second variable not Int"
              _ -> error "first variable not Int"
       Mul -> case v1 of 
              I i -> case v2 of 
                     I j -> (I (i * j))
                     _ -> error "second variable not Int"
              _ -> error "first variable not Int"
       Less -> case v1 of 
              I i -> case v2 of 
                     I j -> if (i < j) then (I 1) else (I 0)
                     _ -> error "second variable not Int"
              _ -> error "first variable not Int"
       Equal -> case v1 of 
              I i -> case v2 of 
                     I j -> if (i == j) then (I 1) else (I 0)
                     _ -> error "second variable not Int"
              _ -> error "first variable not Int"
       Index -> case v1 of 
              A array -> case v2 of 
                     I i -> case (findIndex i array) of 
                            Just j -> (I j)
                            Nothing -> (I 0)
                     _ -> error "second variable not Int"
              _ -> error "first variable not array"
       
findIndex :: Eq a => a -> [(a,b)] -> Maybe b
findIndex a [] = Nothing
findIndex a ((a1, b1):abs) = 
       if (a == a1)
              then Just b1
              else findIndex a abs

-- Задача 4 ------------------------------------
evExp ::  Exp -> [FunDef] -> StateP -> Value 
evExp e dfx st = case e of 
       Const i -> I i
       Var id -> case (findIndex id st) of 
              Just v -> v
              _ -> error "variable not found"
       OpApp op e1 e2 -> applyOp op (evExp e1 dfx st) (evExp e2 dfx st)
       Cond e1 e2 e3 -> case (evExp e1 dfx st) of 
              I i -> if (i == 0) 
                     then (evExp e3 dfx st)
                     else (evExp e2 dfx st)
              _ -> error "condition not Int"
       FunApp id exps -> case (findIndex id dfx) of 
              Just (varDef, exp) -> evExp exp dfx (zip (
                                          map(\x -> case x of 
                                                 Int i -> i
                                                 Arr a -> a
                                          ) varDef
                                   ) (evArgs exps dfx st))
              _ -> error "function not found"

evArgs :: [Exp] -> [FunDef] -> StateP -> [Value]  
evArgs [] f s = []
evArgs e f s = map(\x -> evExp x f s) e

-- Задача 5 ------------------------------------
evStmt :: Stmt -> [FunDef] -> [ProcDef] -> StateP -> StateP
evStmt s dfx dpx st = case s of 
       Assign id exp -> updateValue id (evExp exp dfx st) st
       AssignA id exp1 exp2 -> updateValue id (updateArray (findIndex id st) (evExp exp1 dfx st) (evExp exp2 dfx st)) st
              where 
                     updateArray :: Maybe Value -> Value -> Value -> Value
                     updateArray a v1 v2 = case a of 
                            Just (A array) -> case v1 of 
                                   I i -> case v2 of 
                                          I j -> A (updateValue i j array)
                                          _ -> error "second variable not Int"
                                   _ -> error "first variable not Int"
                            _ -> error "array variable not Array"
       If exp stmt1 stmt2 -> case (evExp exp dfx st) of 
              I i -> if (i == 0) 
                     then (evStmt stmt2 dfx dpx st)
                     else (evStmt stmt1 dfx dpx st)
              _ -> error "not int"
       While exp stmt -> case (evExp exp dfx st) of 
              I i -> if (i == 0) 
                     then st
                     else (evStmt (While exp stmt) dfx dpx (evStmt stmt dfx dpx st))
              _ -> error "condition not IInt"
       Call id exps -> case (findIndex id dpx) of 
              Just (varDef, stmt) -> (evStmt stmt dfx dpx st)
              _ -> error "procedure not found"
       Block varDef stmts -> []

-- Задача 6 ------------------------------------
iswfExp :: Exp -> VarEnv -> FunEnv -> Maybe Type   
iswfExp e ve fe = undefined

-- Задача 7 ------------------------------------
iswfStmt :: Stmt -> VarEnv -> FunEnv -> ProcEnv -> Bool
iswfStmt = undefined

-- Задача 8 ------------------------------------
iswfFunDef :: FunDef -> FunEnv -> Bool
iswfFunDef = undefined 

iswfProcDef :: ProcDef -> VarEnv -> FunEnv -> ProcEnv -> Bool
iswfProcDef = undefined

-- Задача 9 ------------------------------------
iswfProgram :: Program -> Bool
iswfProgram = undefined 


--- Допоміжні функції -----------------------------
lookUp :: Eq a => a -> [(a,b)] -> b
-- Передумова: Пара з ключом a є в списку пар abx
lookUp a abx = maybe (error "lookUp") id (lookup a abx) 

-- формує початкове значення змінної
initv :: VarDef -> (Id, Value)
initv (Arr v) = (v, A [])
initv (Int v) = (v, I 0) 

-- Реалізація виконання програми 
evProgram :: Program -> StateP 
evProgram (dvx, dfx, dpx) = 
   let sb = map initv dvx 
       ( _, s) = lookUp "main" dpx      
   in  evStmt s dfx dpx sb   

--  iswfOp o ts - перевіряє коректність типів операндів ts 
--     бінарної операції o і формує тип результату Just t або Nothing  
iswfOp :: Op -> [Type] -> Maybe Type 
iswfOp Add   [It,It] = Just It
iswfOp Minus [It,It] = Just It
iswfOp Mul   [It,It] = Just It
iswfOp Less  [It,It] = Just It
iswfOp Equal [It,It] = Just It
iswfOp Index [At,It] = Just It
iswfOp _      _      = Nothing

--  iswfCond ts - перевіряє коректність  типів операндів ts
--     умовного виразу і формує тип результату Just t або Nothing 
iswfCond :: [Type] -> Maybe Type 
iswfCond [It,It,It] = Just It
iswfCond [It,At,At] = Just At
iswfCond _          = Nothing 

-- iswfAssignA ts перевіряє коректність  типів операндів ts
--   операції присвоювання значення елементу масива 
iswfAssignA :: [Type] -> Bool
iswfAssignA [At,It,It] = True 
iswfAssignA _          = False  

---- Дані для тестування  -----------------------
-- Стан для тестування
sampleState :: StateP
sampleState = [("x",I 5),("y",I 2),("a", A [(2,3),(0,4), (1,2)])]

varEnv :: VarEnv 
varEnv = [("x",It), ("y",It), ("a",At)]

-- Функція максимум двох чисел 
-- func biggest(m,n)= (m<n ? n : m)
biggest :: FunDef
biggest =("biggest",
          ([Int "m", Int "n"], 
           Cond (OpApp  Less (Var "m") (Var "n"))  (Var "n")  (Var "m")                                                                
           )
         )
-- Функція, що обчислює число Фібоначчі
-- func fib(n) = (n<3 ? 1 : fib(n-1) + fib(n-2))
fib :: FunDef
fib = ("fib",
       ([Int "n"], 
        Cond (OpApp Less (Var "n") (Const 3))
             (Const 1)
             (OpApp Add (FunApp "fib" [OpApp Minus (Var "n") (Const 1)])
                        (FunApp "fib" [OpApp Minus (Var "n") (Const 2)]))
       )
      )

-- Функція - сума елементів масиву 0..n ...
-- func sumA(a[],n) = (n<0 ? 0 : a[n] + sumA (a,n-1))
sumA :: FunDef
sumA = ("sumA",
        ([Arr "a", Int "n"],
         Cond (OpApp Less (Var "n") (Const 0)) 
              (Const 0)
              (OpApp Add (OpApp Index (Var "a") (Var "n"))
                         (FunApp "sumA" [Var "a", OpApp Minus (Var "n")(Const 1)])
              )
        )
       )

funEnv :: FunEnv
funEnv = [("biggest",[It,It]),("fib", [It]),("sumA",[At,It])]

-- Приклад оператору - блоку 
sampleBlock :: Stmt 
sampleBlock = Block [Arr "b"]
                 [AssignA "b" (Const 0) (Const 9), AssignA "b" (Const 2) (Const 5),
                  AssignA "b" (Const 3) (Const 7), AssignA "b" (Const 5) (Const 1),
                  Call "sumA1" [Var "b", Const 5]
                 ]

-- Процедура - додавання двох чисел...
-- proc gAdd(x,y) gSum = x + y 
gAdd :: ProcDef
gAdd = ("gAdd", 
        ([Int "x", Int "y"], 
         Assign "gSum" (OpApp Add (Var "x") (Var "y"))
        )
       )

-- Процедура - сума елементів масиву 0..n ...
-- proc sumA1(a[],n) {i;limit;
--      sA=0; i=0; limit=n+1;
--      while (i<limit){sA=sA+a[i]; i=i+1}
--                   }
sumA1 :: ProcDef
sumA1 = ("sumA1",
         ([Arr "a", Int "n"], 
          Block [Int "i", Int "limit"] 
            [Assign "sA" (Const 0), Assign "i" (Const 0),
             Assign "limit" (OpApp Add (Var "n") (Const 1)),
             While (OpApp Less (Var "i") (Var "limit"))
                   (Block [] 
                     [Assign "sA" (OpApp Add (Var "sA")
                                  (OpApp Index (Var "a") (Var "i"))),
                      Assign "i" (OpApp Add (Var "i") (Const 1))
                     ]
                   )
            ]
         )
        )

procEnv :: ProcEnv 
procEnv = [("gAdd",[It,It]),("sumA1",[At,It])]

-- Повні програми
-- gSum; 
-- proc gAdd(x,y) gSum = x + y 
-- proc main() call gAdd(5,10)   
pr1 :: Program
pr1 = ([Int "gSum"], [], [gAdd, ("main",([],Call "gAdd" [Const  5, Const 10]))])

-- sA
-- proc sumA1(a[],n) {i;limit; .... } 
-- proc main() {b[]; b[0]=9; b[2]=5; b[3]=7; b[5]=1;
--                   call sumA1 (b,5)
--             }

pr2 :: Program
pr2 = ([Int "sA"], [], 
       [sumA1, 
        ("main",([], sampleBlock))
       ])
