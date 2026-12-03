{-# LANGUAGE InstanceSigs #-}
module State where
import Scanner (Token)

data Value = Unit
            | VNull
            | VInt Int
            | VFloat Float
            | VBool Bool
            | VChar Char
            | VString String
            | VList [Value]
            | VRecord String [(String, Value)]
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
    (==) (VRecord t1 f1) (VRecord t2 f2) = t1 Prelude.== t2 && f1 Prelude.== f2
    (==) Unit Unit = True
    (==) VNull VNull = True
    (==) _ _ = False

instance Ord Value where
    (<=):: Value->Value->Bool
    (<=) (VInt i1) (VInt i2) = i1 Prelude.<= i2
    (<=) (VFloat f1) (VFloat f2) = f1 Prelude.<= f2
    (<=) (VInt i1) (VFloat f2) = fromIntegral i1 Prelude.<= f2
    (<=) (VFloat f1) (VInt i2) = f1 Prelude.<= fromIntegral i2
    (<=) (VChar c1) (VChar c2) = c1 Prelude.<= c2
    (<=) (VString s1) (VString s2) = s1 Prelude.<= s2
    (<=) _ _ = error "Tipos incompativeis na comparacao"

data Type =  UnitType
            | NullType
            | IntType    
            | FloatType 
            | BoolType 
            | CharType
            | StringType 
            | ListType
            | UserType String
            | OptionalType Type
            deriving(Eq,Show)  


type VarTable = [(String,Type,Value,Int,String)]
type FuncTable = [(String,[String],[Token])]
type ExecutionStack = ([(String,[Token],Value,Bool)],Int)
type TypeDef = (String, [(String, Type)])
type TypeTable = [TypeDef]
type ProgramState = (VarTable,FuncTable,ExecutionStack,Bool,Int,TypeTable)

getType:: Value -> Type
getType VNull = NullType
getType (VInt _) = IntType   
getType (VFloat _) = FloatType 
getType (VBool _) = BoolType 
getType (VChar _) = CharType 
getType (VString _) = StringType 
getType (VList _) = ListType
getType (VRecord name _) = UserType name
getType Unit = UnitType 

type_insert :: TypeDef -> TypeTable -> Either String TypeTable
type_insert (name, fields) table
    | any (\(n, _) -> n == name) table =
        Left ("Tipo ja declarado: " ++ name)
    | length (map fst fields) /= length (uniqueNames (map fst fields)) =
        Left ("Campo duplicado na declaracao do tipo: " ++ name)
    | otherwise =
        Right (table ++ [(name, fields)])
  where
    uniqueNames [] = []
    uniqueNames (fieldName:rest) = fieldName : uniqueNames (filter (/= fieldName) rest)


type_search :: String -> TypeTable -> Maybe [(String, Type)]
type_search _ [] = Nothing
type_search name ((n, fields):rest)
    | name == n = Just fields
    | otherwise = type_search name rest

-- Verifica se um valor corresponde ao tipo declarado

valueMatchesType :: Value -> Type -> Bool
valueMatchesType VNull (OptionalType _) = True
valueMatchesType value (OptionalType innerType) =
    valueMatchesType value innerType
valueMatchesType value expectedType =
    getType value == expectedType

typeFromName :: String -> Type
typeFromName name = case name of
    "int" -> IntType
    "float" -> FloatType
    "bool" -> BoolType
    "char" -> CharType
    "string" -> StringType
    _ -> UserType name

typeNameExists :: String -> TypeTable -> Bool
typeNameExists name table =
    any (== name) ["int", "float", "bool", "char", "string"] ||
    any ((== name) . fst) table

record_update_checked :: Value -> String -> Value -> TypeTable -> Either String Value
record_update_checked (VRecord name fields) field newValue table = do
    schema <- maybe (Left ("Tipo inexistente: " ++ name)) Right (type_search name table)
    expected <- maybe (Left ("Campo inexistente: " ++ field)) Right (lookup field schema)
    if valueMatchesType newValue expected
        then record_update (VRecord name fields) field newValue
        else Left ("Tipo incorreto para o campo " ++ field)
record_update_checked _ _ _ _ = Left "A variavel nao e um registro"


-- Criação de registros

record_create :: String -> [(String, Value)] -> TypeTable
              -> Either String Value
record_create name values table =
    case type_search name table of
        Nothing ->
            Left ("Tipo inexistente: " ++ name)

        Just fields ->
            if length (map fst values) /= length fields ||
               length (map fst values) /= length (uniqueNames (map fst values)) ||
               any (\(fieldName, _) -> not (any ((== fieldName) . fst) values)) fields
                then Left "Campos duplicados, ausentes ou quantidade incorreta"
                else
                    if and (map (\(fieldName, expectedType) ->
                        maybe False (\value -> valueMatchesType value expectedType)
                            (lookup fieldName values)) fields)
                    then Right (VRecord name
                        [(fieldName, value) | (fieldName, _) <- fields,
                            Just value <- [lookup fieldName values]])
                    else Left "Tipo de valor incorreto em um campo do registro"
  where
    uniqueNames [] = []
    uniqueNames (fieldName:rest) = fieldName : uniqueNames (filter (/= fieldName) rest)


-- Acesso aos campos de registros

record_get :: Value -> String -> Either String Value
record_get (VRecord _ fields) field =
    case lookup field fields of
        Just value -> Right value
        Nothing -> Left ("Campo inexistente: " ++ field)

record_get _ _ =
    Left "A variavel nao e um registro"


-- Atualização de campos de registros

record_update :: Value -> String -> Value -> Either String Value
record_update (VRecord name fields) field newValue =
    if any ((== field) . fst) fields
        then Right (VRecord name
            (map (\(n, v) ->
                if n == field
                    then (n, newValue)
                    else (n, v)) fields))
        else Left ("Campo inexistente: " ++ field)

record_update _ _ _ =
    Left "A variavel nao e um registro"


incompatible :: String -> Value -> Value -> a
incompatible op v1 v2 =
    error ("Tipos incompativeis em " ++ op ++ ": " ++
           show (getType v1) ++ " e " ++
           show (getType v2))

-- Funções para cálculo de expressões

calcOr :: [Value] -> Value
calcOr [] = VBool False
calcOr (x:xs) =
    case (x, calcOr xs) of
        (VBool b1, VBool b2) -> VBool (b1 || b2)
        _ -> error "Operador or exige valores booleanos"


calcAnd :: [Value] -> Value
calcAnd [] = VBool True
calcAnd (x:xs) =
    case (x, calcAnd xs) of
        (VBool b1, VBool b2) -> VBool (b1 && b2)
        _ -> error "Operador and exige valores booleanos"


calcSum :: [Value] -> Value
calcSum [] = VInt 0
calcSum (x:xs) =
    case calcSum xs of
        VFloat r2 ->
            case x of
                VFloat r1 -> VFloat (r1 + r2)
                VInt r1 -> VFloat (fromIntegral r1 + r2)
                _ -> incompatible "+" x (VFloat r2)

        VInt r2 ->
            case x of
                VFloat r1 -> VFloat (r1 + fromIntegral r2)
                VInt r1 -> VInt (r1 + r2)
                _ -> incompatible "+" x (VInt r2)

        other -> incompatible "+" x other


calcMinus :: [Value] -> Value
calcMinus [] = VInt 0
calcMinus (x:xs) =
    case calcMinus xs of
        VFloat r2 ->
            case x of
                VFloat r1 -> VFloat (r1 - r2)
                VInt r1 -> VFloat (fromIntegral r1 - r2)
                _ -> incompatible "-" x (VFloat r2)

        VInt r2 ->
            case x of
                VFloat r1 -> VFloat (r1 - fromIntegral r2)
                VInt r1 -> VInt (r1 - r2)    
                _ -> incompatible "-" x (VInt r2)

        other -> incompatible "-" x other


calcProd :: [Value] -> Value
calcProd [] = VInt 1
calcProd (x:xs) =
    case calcProd xs of
        VFloat r2 ->
            case x of
                VFloat r1 -> VFloat (r1 * r2)
                VInt r1 -> VFloat (fromIntegral r1 * r2)
                _ -> incompatible "*" x (VFloat r2)

        VInt r2 ->
            case x of
                VFloat r1 -> VFloat (r1 * fromIntegral r2)
                VInt r1 -> VInt (r1 * r2)
                _ -> incompatible "*" x (VInt r2)

        other -> incompatible "*" x other


calcDiv :: [Value] -> Value
calcDiv [] = VFloat 1
calcDiv (x:xs) =
    case calcDiv xs of
        VFloat r2 ->
            case x of
                VFloat r1 -> VFloat (r1 / r2)
                VInt r1 -> VFloat (fromIntegral r1 / r2)
                _ -> incompatible "/" x (VFloat r2)

        VInt r2 ->
            case x of
                VFloat r1 -> VFloat (r1 / fromIntegral r2)
                VInt r1 -> VFloat (fromIntegral r1 / fromIntegral r2)
                _ -> incompatible "/" x (VInt r2)

        other -> incompatible "/" x other


calcRem :: [Value] -> Value
calcRem [x] =
    case x of
        VFloat r -> VInt (round r)
        VInt _ -> x
        _ -> error ("Tipo incompativel em %: " ++ show (getType x))

calcRem (x:xs) =
    case calcRem xs of
        VFloat r2 ->
            case x of
                VFloat r1 -> VInt (mod (round r1) (round r2))
                VInt r1 -> VInt (mod r1 (round r2))
                _ -> incompatible "%" x (VFloat r2)

        VInt r2 ->
            case x of
                VFloat r1 -> VInt (mod (round r1) r2)
                VInt r1 -> VInt (mod r1 r2)
                _ -> incompatible "%" x (VInt r2)

        other -> incompatible "%" x other

calcRem [] = error "Operacao de modulo sem operandos"


calcExp :: [Value] -> Value
calcExp [] = VInt 1
calcExp (x:xs) =
    case calcExp xs of
        VFloat r2 ->
            case x of
                VFloat r1 -> VFloat (r1 ^ round r2)
                VInt r1 -> VInt (r1 ^ round r2)
                _ -> incompatible "^" x (VFloat r2)

        VInt r2 ->
            case x of
                VFloat r1 -> VFloat (r1 ^ r2)
                VInt r1 -> VInt (r1 ^ r2)
                _ -> incompatible "^" x (VInt r2)

        other -> incompatible "^" x other

-- Funções para as listas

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
listUpdate _ [] newValue =
    Right newValue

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


-- Funções para a tabela de funções

functable_insert :: (String, [String], [Token]) -> FuncTable -> FuncTable
functable_insert func [] = [func]

functable_insert (id1, params1, pc1) ((id2, params2, pc2):t) =
    if id1 Prelude.== id2
        then error "Múltiplas declarações para mesma função"
        else (id2, params2, pc2) :
             functable_insert (id1, params1, pc1) t


func_search :: String -> ProgramState -> (String, [String], [Token])
func_search s (vt, ft, exs, act, iden, tt) =
    case ft of
        [] ->
            error "Função inexistente"

        (id1, pr, ct):xs ->
            if s Prelude.== id1
                then (id1, pr, ct)
                else func_search s (vt, xs, exs, act, iden, tt)


-- Funções para a tabela de símbolos

symtable_insert :: (String, Type, Value, Int, String)
                -> VarTable
                -> VarTable

symtable_insert symbol [] = [symbol]

symtable_insert (id1, t1, v1, iden1, ar1)
                ((id2, t2, v2, iden2, ar2):t) =
    if id1 Prelude.== id2 && ar1 Prelude.== ar2
        then (id1, t1, v1, iden2, ar2) : t
        else (id2, t2, v2, iden2, ar2) :
             symtable_insert (id1, t1, v1, iden1, ar1) t


symtable_update :: (String, Type, Value, Int, String)
                -> VarTable
                -> VarTable

symtable_update _ [] =
    error "variable not found"

symtable_update (id1, t1, v1, iden1, ar1)
                ((id2, t2, v2, iden2, ar2):t) =
    if id1 Prelude.== id2 && ar1 Prelude.== ar2
        then (id1, t1, v1, iden2, ar2) : t
        else (id2, t2, v2, iden2, ar2) :
             symtable_update (id1, t1, v1, iden1, ar1) t


symtable_remove :: (String, Type, Value, Int, String)
                -> VarTable
                -> VarTable

symtable_remove _ [] =
    error "variable not found"

symtable_remove (id1, t1, v1, iden1, ar1)
                ((id2, t2, v2, iden2, ar2):t) =
    if id1 Prelude.== id2
        then t
        else (id2, t2, v2, iden2, ar2) :
             symtable_remove (id1, t1, v1, iden1, ar1) t


-- Operações sobre ProgramState

variable_insert :: (String, Type, Value, Int, String)
                -> ProgramState
                -> ProgramState

variable_insert symbol (vt, ft, exs, act, iden, tt) =
    let nvt = symtable_insert symbol vt
    in (nvt, ft, exs, act, iden, tt)


variable_update :: (String, Type, Value, Int, String)
                -> ProgramState
                -> ProgramState

variable_update symbol (vt, ft, exs, act, iden, tt) =
    let nvt = symtable_update symbol vt
    in (nvt, ft, exs, act, iden, tt)


variable_remove :: (String, Type, Value, Int, String)
                -> ProgramState
                -> ProgramState

variable_remove symbol (vt, ft, exs, act, iden, tt) =
    let nvt = symtable_remove symbol vt
    in (nvt, ft, exs, act, iden, tt)


var_search :: String -> String -> ProgramState
          -> (String, Type, Value, Int, String)

var_search s ar (vt, ft, exs, act, iden, tt) =
    case vt of
        [] ->
            error ("Variável " ++ s ++ " não encontrada")

        (id1, t1, v1, iden1, ar1):xs ->
            if s Prelude.== id1 && ar Prelude.== ar1
                then (id1, t1, v1, iden1, ar1)
                else var_search s ar (xs, ft, exs, act, iden, tt)


function_insert :: (String, [String], [Token])
                -> ProgramState
                -> ProgramState

function_insert func (vt, ft, exs, act, iden, tt) =
    let nft = functable_insert func ft
    in (vt, nft, exs, act, iden, tt)


changeActive :: Bool -> ProgramState -> ProgramState
changeActive b (vt, ft, exs, _, iden, tt) =
    (vt, ft, exs, b, iden, tt)


changeState :: ProgramState -> ProgramState -> ProgramState
changeState ns _ = ns


incrementIdent :: ProgramState -> ProgramState
incrementIdent (vt, ft, exs, act, iden, tt) =
    (vt, ft, exs, act, iden + 1, tt)


decrementIdent :: ProgramState -> ProgramState
decrementIdent (vt, ft, exs, act, iden, tt) =
    (vt, ft, exs, act, iden - 1, tt)


-- Funções para a pilha de execução

executionStack_insert :: (String, [Token])
                      -> ProgramState
                      -> ProgramState

executionStack_insert (ident, tks) (vt, ft, (exs, n), act, iden, tt) =
    (vt, ft,
        ((ident ++ show (n + 1), tks, Unit, False) : exs, n + 1),
        act, iden, tt)


executionStack_atributte_return_value :: Value
                                      -> ProgramState
                                      -> ProgramState

executionStack_atributte_return_value v
    (vt, ft, ((id1, tks, _, _):exs, n), act, iden, tt) =
        (vt, ft, ((id1, tks, v, True):exs, n), act, iden, tt)