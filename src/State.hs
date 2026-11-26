module State where

data Value = Unit
            | VInt Int
            | VFloat Float
            | VBool Bool
            | VChar Char
            | VString String
            | VList [Value]
            deriving(Show)

instance Eq Value where
    (==):: Value->Value->Bool
    (==) (VInt i1) (VInt i2) = i1 Prelude.== i2
    (==) (VFloat f1) (VFloat f2) = f1 Prelude.== f2
    (==) (VInt i1) (VFloat f2) = fromIntegral i1 Prelude.== f2
    (==) (VFloat f1) (VInt i2) = f1 Prelude.== fromIntegral i2
    (==) (VChar c1) (VChar c2) = c1 Prelude.== c2
    (==) (VString s1) (VString s2) = s1 Prelude.== s2
    (==) (VList l1) (VList l2) = l1 Prelude.== l2
    (==) Unit Unit = True

instance Ord Value where
    (<=):: Value->Value->Bool
    (<=) (VInt i1) (VInt i2) = i1 Prelude.<= i2
    (<=) (VFloat f1) (VFloat f2) = f1 Prelude.<= f2
    (<=) (VInt i1) (VFloat f2) = fromIntegral i1 Prelude.<= f2
    (<=) (VFloat f1) (VInt i2) = f1 Prelude.<= fromIntegral i2
    (<=) (VChar c1) (VChar c2) = c1 Prelude.<= c2
    (<=) (VString s1) (VString s2) = s1 Prelude.<= s2

data Type =  UnitType
            | IntType    
            | FloatType 
            | BoolType 
            | CharType
            | StringType 
            deriving(Eq,Show)  


type VarTable = [(String,Type,Value)]
type FuncTable = [(String,[String])]
type ExecutionStack = [Bool]
type ProgramState = (VarTable,FuncTable,ExecutionStack,Bool)

getType:: Value -> Type
getType (VInt _) = IntType   
getType (VFloat _) = FloatType 
getType (VBool _) = BoolType 
getType (VChar _) = CharType 
getType (VString _) = StringType 
getType Unit = UnitType 

-- funções para calculo de expressões
calcOr::[Value] -> Value
calcOr [] = VBool False
calcOr (x:xs) = let VBool b1 = x ; VBool b2 = calcOr xs in (VBool (b1 || b2))

calcAnd::[Value] -> Value
calcAnd [] = VBool True
calcAnd (x:xs) = let VBool b1 = x ; VBool b2 = calcAnd xs in (VBool (b1 && b2))

calcSum::[Value] -> Value
calcSum [] = VInt 0
calcSum (x:xs) = case  calcSum xs of
                VFloat r2 -> case x of
                            VFloat r1 ->VFloat (r1+r2)
                            VInt r1 -> VFloat (fromIntegral r1 + r2)

                VInt r2 ->  case x of
                            VFloat r1 ->VFloat (r1+fromIntegral r2)
                            VInt r1 -> VInt (r1+r2) 

calcMinus::[Value] -> Value
calcMinus [] = VInt 0
calcMinus (x:xs) = case  calcSum xs of
                VFloat r2 -> case x of
                            VFloat r1 ->VFloat (r1-r2)
                            VInt r1 -> VFloat (fromIntegral r1 - r2) 
                VInt r2 ->  case x of
                            VFloat r1 ->VFloat (r1 - fromIntegral r2)
                            VInt r1 -> VInt (r1-r2) 

calcProd::[Value] -> Value
calcProd [] = VInt 1
calcProd (x:xs) = case  calcProd xs of
                VFloat r2 -> case x of
                            VFloat r1 ->VFloat (r1*r2)
                            VInt r1 -> VFloat (fromIntegral r1 * r2) 
                VInt r2 ->  case x of
                            VFloat r1 ->VFloat (r1 * fromIntegral r2)
                            VInt r1 -> VInt (r1*r2) 

calcDiv::[Value] -> Value
calcDiv [] = VFloat 1
calcDiv (x:xs) = case  calcDiv xs of
                VFloat r2 -> case x of
                            VFloat r1 ->VFloat (r1 / r2)
                            VInt r1 -> VFloat (fromIntegral r1 / r2) 
                VInt r2 ->  case x of
                            VFloat r1 ->VFloat (r1 / fromIntegral r2)
                            VInt r1 -> VFloat (fromIntegral r1 / fromIntegral r2) 

calcRem::[Value] -> Value
calcRem [x] = case x of 
                VFloat r -> VInt (round r)
                VInt _ -> x
calcRem (x:xs) = case  calcRem xs of
                VFloat r2 -> case x of
                            VFloat r1 ->VInt (mod (round r1) (round r2))
                            VInt r1 -> VInt ( mod r1 (round r2)) 
                VInt r2 ->  case x of
                            VFloat r1 ->VInt (mod (round r1) r2)
                            VInt r1 -> VInt (mod r1 r2) 
calcExp::[Value] -> Value
calcExp [] = VInt 1
calcExp (x:xs) = case  calcExp xs of
                VFloat r2 -> case x of
                            VFloat r1 ->VFloat (r1 ^ round r2)
                            VInt r1 -> VInt (r1 ^ round r2) 
                VInt r2 ->  case x of
                            VFloat r1 ->VFloat (r1 ^ r2)
                            VInt r1 -> VInt (r1 ^ r2) 

-- funções para a tabela de símbolos

symtable_insert :: (String,Type,Value) -> VarTable-> VarTable
symtable_insert symbol []  = [symbol]
symtable_insert (id1, t1, v1) ((id2, t2 , v2):t) = 
                               if id1 Prelude.== id2 then (id1,t1, v1) : t
                               else (id2,t2, v2) : symtable_insert (id1, t1, v1) t

symtable_update :: (String,Type,Value) -> VarTable-> VarTable
symtable_update _ [] = error "variable not found"
symtable_update (id1, t1, v1) ((id2, t2 , v2):t) = 
                               if id1 Prelude.== id2 then (id1,t1, v1) : t
                               else (id2,t2, v2) : symtable_update (id1, t1, v1) t

symtable_remove :: (String,Type,Value) -> VarTable-> VarTable
symtable_remove _ [] = error "variable not found"
symtable_remove (id1,t1,v1) ((id2, t2 , v2):t) = 
                               if id1 Prelude.== id2 then t
                               else (id2,t2, v2) : symtable_remove (id1, t1, v1) t   

variable_insert :: (String,Type,Value) -> ProgramState -> ProgramState  
variable_insert symbol ps = 
    let (vt,ft,exs,act) = ps
        nvt = symtable_insert symbol vt
    in (nvt,ft,exs,act)

variable_update :: (String,Type,Value) -> ProgramState -> ProgramState  
variable_update symbol ps = 
    let (vt,ft,exs,act) = ps
        nvt = symtable_update symbol vt
    in (nvt,ft,exs,act)                       

variable_remove :: (String,Type,Value) -> ProgramState -> ProgramState  
variable_remove symbol ps = 
    let (vt,ft,exs,act) = ps
        nvt = symtable_remove symbol vt
    in (nvt,ft,exs,act)   

var_search :: String -> ProgramState -> (String,Type,Value)
var_search s ps =let (vt,ft,exs,act) = ps in
                    case vt of
                        [] -> error "Variable not found"
                        (id1,t1,v1):xs -> if s Prelude.== id1 then (id1,t1,v1) else var_search s (xs,ft,exs,act)     
                        
changeActive :: Bool -> ProgramState -> ProgramState
changeActive b (vt,ft,exs,_) = (vt,ft,exs,b)  

changeState :: ProgramState -> ProgramState -> ProgramState
changeState ns _ = ns