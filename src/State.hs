{-# LANGUAGE InstanceSigs #-}
module State where
import Scanner (Token)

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
    (==) (VBool b1) (VBool b2) = b1 Prelude.== b2
    (==) (VList l1) (VList l2) = l1 Prelude.== l2
    (==) Unit Unit = True
    (==) _ _ = False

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
            | ListType
            deriving(Eq,Show)  


type VarTable = [(String,Type,Value,Int,String)]
type FuncTable = [(String,[String],[Token])]
type ExecutionStack = ([(String,[Token],Value,Bool)],Int)
type ProgramState = (VarTable,FuncTable,ExecutionStack,Bool,Int)

getType:: Value -> Type
getType (VInt _) = IntType   
getType (VFloat _) = FloatType 
getType (VBool _) = BoolType 
getType (VChar _) = CharType 
getType (VString _) = StringType 
getType (VList _) = ListType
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

-- função para as listas

listAccess :: Value -> [Value] -> Either String Value
listAccess value [] = Right value
listAccess (VList values) (VInt i : rest)
    | i < 0 || i >= length values =
        Left "Indice fora dos limites da lista"
    | otherwise =
        listAccess (values !! i) rest
listAccess (VList _) _ =
    Left "O indice deve ser um inteiro"
listAccess _ _ =
    Left "O valor acessado nao e uma lista"

listUpdate :: Value -> [Value] -> Value -> Either String Value
listUpdate _ [] newValue = Right newValue
listUpdate (VList values) (VInt i : rest) newValue
    | i < 0 || i >= length values =
        Left "Indice fora dos limites da lista"
    | otherwise =
        case listUpdate (values !! i) rest newValue of
            Left msg -> Left msg

            Right v ->
                Right (VList (take i values ++ [v] ++ drop (i + 1) values))
listUpdate (VList _) _ _ =
    Left "O indice deve ser um inteiro"
listUpdate _ _ _ =
    Left "O valor acessado nao e uma lista"

-- funções para a tabela de funções

functable_insert :: (String,[String],[Token]) -> FuncTable-> FuncTable
functable_insert func []  = [func]
functable_insert (id1,params1,pc1) ((id2,params2,pc2):t) = 
                               if id1 Prelude.== id2 then error "Múltiplas declarações para mesma função"
                               else (id2,params2,pc2) : functable_insert (id1,params1,pc1) t

func_search :: String -> ProgramState -> (String,[String],[Token])
func_search s ps =let (vt,ft,exs,act,iden) = ps in
                    case ft of
                        [] -> error "Função inexistente"
                        (id1,pr,ct):xs -> if s Prelude.== id1 then (id1,pr,ct) else func_search s (vt,xs,exs,act,iden)   

-- funções para a tabela de símbolos
symtable_insert :: (String,Type,Value,Int,String) -> VarTable-> VarTable
symtable_insert symbol []  = [symbol]
symtable_insert (id1,t1,v1,iden1,ar1) ((id2,t2,v2,iden2,ar2):t) = 
                               if id1 Prelude.== id2 && ar1 Prelude.== ar2 then (id1,t1,v1,iden2,ar2) : t
                               else (id2,t2,v2,iden2,ar2) : symtable_insert (id1,t1,v1,iden1,ar1) t

symtable_update :: (String,Type,Value,Int,String) -> VarTable-> VarTable
symtable_update _ [] = error "variable not found"
symtable_update (id1,t1,v1,iden1,ar1) ((id2,t2,v2,iden2,ar2):t) = 
                               if id1 Prelude.== id2 && ar1 Prelude.== ar2 then (id1,t1, v1, iden2, ar2) : t
                               else (id2,t2,v2,iden2,ar2) : symtable_update (id1,t1,v1,iden1,ar1) t

symtable_remove :: (String,Type,Value,Int,String) -> VarTable-> VarTable
symtable_remove _ [] = error "variable not found"
symtable_remove (id1,t1,v1,iden1,ar1) ((id2,t2,v2,iden2,ar2):t) = 
                               if id1 Prelude.== id2 then t
                               else (id2,t2,v2,iden2,ar2) : symtable_remove (id1,t1,v1,iden1,ar1) t   

variable_insert :: (String,Type,Value,Int,String) -> ProgramState -> ProgramState  
variable_insert symbol ps = 
    let (vt,ft,exs,act,iden) = ps
        nvt = symtable_insert symbol vt
    in (nvt,ft,exs,act,iden)

variable_update :: (String,Type,Value,Int,String) -> ProgramState -> ProgramState  
variable_update symbol ps = 
    let (vt,ft,exs,act,iden) = ps
        nvt = symtable_update symbol vt
    in (nvt,ft,exs,act,iden)                       

variable_remove :: (String,Type,Value,Int,String) -> ProgramState -> ProgramState  
variable_remove symbol ps = 
    let (vt,ft,exs,act,iden) = ps
        nvt = symtable_remove symbol vt
    in (nvt,ft,exs,act,iden)   

var_search :: String -> String -> ProgramState -> (String,Type,Value,Int,String)
var_search s ar ps =let (vt,ft,exs,act,iden) = ps in
                    case vt of
                        [] -> error ("Variável " ++ s ++" não encontrada")
                        (id1,t1,v1,iden1,ar1):xs -> if s Prelude.== id1 && ar Prelude.== ar1 then (id1,t1,v1,iden1,ar1) else var_search s ar (xs,ft,exs,act,iden)    

function_insert :: (String,[String],[Token]) -> ProgramState -> ProgramState  
function_insert func ps = 
    let (vt,ft,exs,act,iden) = ps
        nft = functable_insert func ft
    in (vt,nft,exs,act,iden)

changeActive :: Bool -> ProgramState -> ProgramState
changeActive b (vt,ft,exs,_,iden) = (vt,ft,exs,b,iden)  

changeState :: ProgramState -> ProgramState -> ProgramState
changeState ns _ = ns

incrementIdent::  ProgramState -> ProgramState
incrementIdent (vt,ft,exs,act,iden)  = (vt,ft,exs,act,iden + 1)

decrementIdent::  ProgramState -> ProgramState
decrementIdent (vt,ft,exs,act,iden)  = (vt,ft,exs,act,iden - 1)

--funções para pilha de execução

executionStack_insert:: (String,[Token]) -> ProgramState -> ProgramState
executionStack_insert (id,tks) (vt,ft,(exs,n),act,iden) = (vt,ft,((id ++ show (n+1),tks,Unit,False):exs,n+1),act,iden)

executionStack_atributte_return_value:: Value -> ProgramState -> ProgramState
executionStack_atributte_return_value v (vt,ft,((id1,tks,_,_):exs,n),act,iden) = (vt,ft,((id1,tks,v,True):exs,n),act,iden)

