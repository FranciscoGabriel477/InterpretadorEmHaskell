module State where

import Data.List (intercalate)
import Scanner (Token)

data Scope = GlobalScope
           | LocalScope String
           deriving (Eq, Show)

data VarKey = VarKey
  { keyVarName    :: String
  , keyScope      :: Scope
  , keyStackId    :: Int
  , keyFrameDepth :: Int
  } deriving (Eq, Show)

data Value = Unit
           | VInt Int
           | VFloat Float
           | VBool Bool
           | VChar Char
           | VString String
           | VList [Value]
           | VNull
           | VRecord String [(String, Value)]
           | VRef VarKey
           deriving (Eq, Show)

data Type = UnitType
          | IntType
          | FloatType
          | BoolType
          | CharType
          | StringType
          | ListType
          | NullType
          | UserType String
          | OptionalType Type
          deriving (Eq, Show)

data ParamMode = ByVal | ByRef
               deriving (Eq, Show)

data Param = Param ParamMode String
           deriving (Eq, Show)

type VarEntry     = (String, Type, Value)
type VarTable     = [VarEntry]
type FuncEntry    = (String, [Param], [Token])
type FuncTable    = [FuncEntry]
type FieldDef     = (String, Type)
type TypeDef      = (String, [FieldDef])
type TypeTable    = [TypeDef]
type ProgramState = (VarTable, FuncTable, TypeTable, Bool)

initialState :: ProgramState
initialState = ([], [], [], False)

activeStackId :: Int
activeStackId = 0

frameMarker :: String
frameMarker = "$FRAME$"

returnMarker :: String
returnMarker = "$RETURN$"

getType :: Value -> Type
getType (VInt _)       = IntType
getType (VFloat _)     = FloatType
getType (VBool _)      = BoolType
getType (VChar _)      = CharType
getType (VString _)    = StringType
getType (VList _)      = ListType
getType VNull          = NullType
getType (VRecord tn _) = UserType tn
getType Unit           = UnitType
getType (VRef _)       = error "Descritor interno VRef nao possui tipo primitivo proprio"

typeFromName :: String -> Type
typeFromName "int"    = IntType
typeFromName "float"  = FloatType
typeFromName "bool"   = BoolType
typeFromName "char"   = CharType
typeFromName "string" = StringType
typeFromName "list"   = ListType
typeFromName name     = UserType name

isPrimitiveTypeName :: String -> Bool
isPrimitiveTypeName name = name `elem` ["int", "float", "bool", "char", "string", "list"]

typeNameExists :: String -> TypeTable -> Bool
typeNameExists name tt = isPrimitiveTypeName name || any (\(tn, _) -> tn == name) tt

userTypeExists :: String -> TypeTable -> Bool
userTypeExists name = any (\(tn, _) -> tn == name)

-- Tipos de usuario e tipos opcionais aceitam null para permitir autorreferencia e campos ausentes
coerceForTarget :: Type -> Value -> Either String Value
coerceForTarget (OptionalType _) VNull = Right VNull
coerceForTarget (OptionalType innerType) val = coerceForTarget innerType val
coerceForTarget (UserType _) VNull = Right VNull
coerceForTarget targetType val
    | targetType == actualType = Right val
    | targetType == FloatType, VInt i <- val = Right (VFloat (fromIntegral i))
    | otherwise =
        Left ("Erro de tipo: esperado " ++ show targetType ++ ", recebido " ++ show actualType)
  where
    actualType = getType val

assignWithNullPromotion :: Type -> Value -> Either String (Type, Value)
assignWithNullPromotion NullType val =
    case getType val of
      NullType    -> Right (NullType, VNull)
      UserType tn -> Right (OptionalType (UserType tn), val)
      otherType   -> Left ("Erro de tipo: esperado NullType, recebido " ++ show otherType)
assignWithNullPromotion targetType val = do
    coercedVal <- coerceForTarget targetType val
    Right (targetType, coercedVal)

calcOr :: [Value] -> Value
calcOr [] = VBool False
calcOr (VBool b1 : xs) =
    case calcOr xs of
      VBool b2 -> VBool (b1 || b2)
      other    -> error ("Operacao 'or' invalida para o tipo " ++ show (getType other))
calcOr (other : _) =
    error ("Operacao 'or' requer operandos booleanos; recebido " ++ show (getType other))

calcAnd :: [Value] -> Value
calcAnd [] = VBool True
calcAnd (VBool b1 : xs) =
    case calcAnd xs of
      VBool b2 -> VBool (b1 && b2)
      other    -> error ("Operacao 'and' invalida para o tipo " ++ show (getType other))
calcAnd (other : _) =
    error ("Operacao 'and' requer operandos booleanos; recebido " ++ show (getType other))

calcSum :: [Value] -> Value
calcSum = foldl1 addVal
  where
    addVal (VInt r1) (VInt r2)     = VInt (r1 + r2)
    addVal (VFloat r1) (VFloat r2) = VFloat (r1 + r2)
    addVal (VInt r1) (VFloat r2)   = VFloat (fromIntegral r1 + r2)
    addVal (VFloat r1) (VInt r2)   = VFloat (r1 + fromIntegral r2)
    addVal v1 v2 =
        error ("Operacao '+' invalida entre " ++ show (getType v1) ++ " e " ++ show (getType v2))

calcMinus :: [Value] -> Value
calcMinus = foldl1 subVal
  where
    subVal (VInt r1) (VInt r2)     = VInt (r1 - r2)
    subVal (VFloat r1) (VFloat r2) = VFloat (r1 - r2)
    subVal (VInt r1) (VFloat r2)   = VFloat (fromIntegral r1 - r2)
    subVal (VFloat r1) (VInt r2)   = VFloat (r1 - fromIntegral r2)
    subVal v1 v2 =
        error ("Operacao '-' invalida entre " ++ show (getType v1) ++ " e " ++ show (getType v2))

calcProd :: [Value] -> Value
calcProd = foldl1 mulVal
  where
    mulVal (VInt r1) (VInt r2)     = VInt (r1 * r2)
    mulVal (VFloat r1) (VFloat r2) = VFloat (r1 * r2)
    mulVal (VInt r1) (VFloat r2)   = VFloat (fromIntegral r1 * r2)
    mulVal (VFloat r1) (VInt r2)   = VFloat (r1 * fromIntegral r2)
    mulVal v1 v2 =
        error ("Operacao '*' invalida entre " ++ show (getType v1) ++ " e " ++ show (getType v2))

calcDiv :: [Value] -> Value
calcDiv = foldl1 divVal
  where
    divVal _ (VInt 0)              = error "Divisao por zero"
    divVal _ (VFloat 0.0)          = error "Divisao por zero"
    divVal (VInt r1) (VInt r2)     = VFloat (fromIntegral r1 / fromIntegral r2)
    divVal (VFloat r1) (VFloat r2) = VFloat (r1 / r2)
    divVal (VInt r1) (VFloat r2)   = VFloat (fromIntegral r1 / r2)
    divVal (VFloat r1) (VInt r2)   = VFloat (r1 / fromIntegral r2)
    divVal v1 v2 =
        error ("Operacao '/' invalida entre " ++ show (getType v1) ++ " e " ++ show (getType v2))

calcRem :: [Value] -> Value
calcRem = foldl1 remVal
  where
    remVal _ (VInt 0)          = error "Modulo por zero"
    remVal (VInt r1) (VInt r2) = VInt (mod r1 r2)
    remVal v1 v2 =
        error ("Operacao '%' requer operandos inteiros; recebido " ++ show (getType v1) ++ " e " ++ show (getType v2))

calcExp :: [Value] -> Value
calcExp = foldr1 expVal
  where
    expVal (VInt r1) (VInt r2)     = VInt (r1 ^ r2)
    expVal (VFloat r1) (VInt r2)   = VFloat (r1 ^ r2)
    expVal (VInt r1) (VFloat r2)   = VFloat (fromIntegral r1 ** r2)
    expVal (VFloat r1) (VFloat r2) = VFloat (r1 ** r2)
    expVal v1 v2 =
        error ("Operacao '^' invalida entre " ++ show (getType v1) ++ " e " ++ show (getType v2))

compareValues :: String -> Value -> Value -> Either String Ordering
compareValues _ (VInt a) (VInt b)       = Right (compare a b)
compareValues _ (VFloat a) (VFloat b)   = Right (compare a b)
compareValues _ (VInt a) (VFloat b)     = Right (compare (fromIntegral a) b)
compareValues _ (VFloat a) (VInt b)     = Right (compare a (fromIntegral b))
compareValues _ (VChar a) (VChar b)     = Right (compare a b)
compareValues _ (VString a) (VString b) = Right (compare a b)
compareValues op v1 v2 =
    Left ("Operacao relacional '" ++ op ++ "' invalida entre tipos incompativeis: "
          ++ show (getType v1) ++ " e " ++ show (getType v2))

equalValues :: Value -> Value -> Either String Bool
equalValues (VInt a) (VInt b)           = Right (a == b)
equalValues (VFloat a) (VFloat b)       = Right (a == b)
equalValues (VInt a) (VFloat b)         = Right (fromIntegral a == b)
equalValues (VFloat a) (VInt b)         = Right (a == fromIntegral b)
equalValues (VBool a) (VBool b)         = Right (a == b)
equalValues (VChar a) (VChar b)         = Right (a == b)
equalValues (VString a) (VString b)     = Right (a == b)
equalValues VNull VNull                 = Right True
equalValues VNull (VRecord _ _)         = Right False
equalValues (VRecord _ _) VNull         = Right False
equalValues (VRecord t1 f1) (VRecord t2 f2)
    | t1 /= t2 || length f1 /= length f2 = Right False
    | otherwise = equalFields f1 f2
  where
    equalFields [] [] = Right True
    equalFields ((k1, v1):xs) ((k2, v2):ys)
        | k1 /= k2  = Right False
        | otherwise = do
            eqVal <- equalValues v1 v2
            if eqVal then equalFields xs ys else Right False
    equalFields _ _ = Right False
equalValues (VList l1) (VList l2)       = equalLists l1 l2
  where
    equalLists [] []         = Right True
    equalLists (x:xs) (y:ys) = do
        eqHead <- equalValues x y
        if eqHead then equalLists xs ys else Right False
    equalLists _ _           = Right False
equalValues Unit Unit                   = Right True
equalValues v1 v2 =
    Left ("Operacao '==' invalida entre tipos incompativeis: "
          ++ show (getType v1) ++ " e " ++ show (getType v2))

formatValue :: Value -> String
formatValue (VInt a)    = show a
formatValue (VFloat a)  = show a
formatValue (VChar a)   = show a
formatValue (VBool a)   = show a
formatValue (VString a) = show a
formatValue VNull       = "null"
formatValue (VList xs)  = "[" ++ intercalate ", " (map formatValue xs) ++ "]"
formatValue (VRecord tName fields) =
    tName ++ "(" ++ intercalate ", " [fn ++ " = " ++ formatValue fv | (fn, fv) <- fields] ++ ")"
formatValue (VRef k)    = show k
formatValue Unit        = "()"

splitFrames :: VarTable -> [(Int, Scope, [VarEntry])]
splitFrames [] = [(0, GlobalScope, [])]
splitFrames vt =
    let (topEntries, rest) = break (\(n, _, _) -> n == frameMarker) vt
    in case rest of
         [] -> [(0, GlobalScope, topEntries)]
         ((_, _, VString scopeName) : below) ->
             let lowerFrames = splitFrames below
                 prevDepth   = case lowerFrames of
                                 ((d, _, _):_) -> d
                                 []            -> 0
             in (prevDepth + 1, LocalScope scopeName, topEntries) : lowerFrames
         (_ : below) ->
             let lowerFrames = splitFrames below
                 prevDepth   = case lowerFrames of
                                 ((d, _, _):_) -> d
                                 []            -> 0
             in (prevDepth + 1, LocalScope "", topEntries) : lowerFrames

rebuildVarTable :: [(Int, Scope, [VarEntry])] -> VarTable
rebuildVarTable []                              = []
rebuildVarTable [(_, _, entries)]               = entries
rebuildVarTable ((_, LocalScope s, entries):xs) =
    entries ++ (frameMarker, UnitType, VString s) : rebuildVarTable xs
rebuildVarTable ((_, GlobalScope, entries):xs)  =
    entries ++ (frameMarker, UnitType, Unit) : rebuildVarTable xs

currentFrameDepth :: ProgramState -> Int
currentFrameDepth (vt, _, _, _) =
    case splitFrames vt of
      ((d, _, _):_) -> d
      []            -> 0

lookupEntry :: String -> [VarEntry] -> Maybe VarEntry
lookupEntry _ [] = Nothing
lookupEntry target (e@(n, _, _):xs)
    | target == n = Just e
    | otherwise   = lookupEntry target xs

upsertEntry :: VarEntry -> [VarEntry] -> [VarEntry]
upsertEntry entry [] = [entry]
upsertEntry entry@(n1, _, _) (h@(n2, _, _):xs)
    | n1 == n2  = entry : xs
    | otherwise = h : upsertEntry entry xs

findFrame :: Int -> Scope -> [(Int, Scope, [VarEntry])] -> Maybe [VarEntry]
findFrame _ _ [] = Nothing
findFrame targetDepth targetScope ((d, sc, entries):xs)
    | targetDepth == d && targetScope == sc = Just entries
    | otherwise                             = findFrame targetDepth targetScope xs

replaceFrame :: Int -> Scope -> [VarEntry] -> [(Int, Scope, [VarEntry])] -> [(Int, Scope, [VarEntry])]
replaceFrame _ _ _ [] = []
replaceFrame targetDepth targetScope newEntries ((d, sc, entries):xs)
    | targetDepth == d && targetScope == sc = (d, sc, newEntries) : xs
    | otherwise                             = (d, sc, entries) : replaceFrame targetDepth targetScope newEntries xs

resolveVarKey :: String -> VarTable -> Either String (VarKey, Type)
resolveVarKey name vt =
    let frames = splitFrames vt
    in case frames of
         [] -> Left "Pilha de execucao vazia"
         ((topDepth, topScope, topEntries):_) ->
             case lookupEntry name topEntries of
               Just (_, t, VRef targetKey) -> Right (targetKey, t)
               Just (_, t, _)              -> Right (VarKey name topScope activeStackId topDepth, t)
               Nothing ->
                   let (baseDepth, baseScope, baseEntries) = last frames
                   in case lookupEntry name baseEntries of
                        Just (_, t, VRef targetKey) -> Right (targetKey, t)
                        Just (_, t, _)              -> Right (VarKey name baseScope activeStackId baseDepth, t)
                        Nothing                     -> Left ("Variavel nao declarada: " ++ name)

lookupByKey :: VarKey -> VarTable -> (Type, Value)
lookupByKey key vt
    | keyStackId key /= activeStackId =
        error ("Pilha de execucao inexistente: " ++ show (keyStackId key))
    | otherwise =
        let frames = splitFrames vt
        in case findFrame (keyFrameDepth key) (keyScope key) frames of
             Just entries ->
                 case lookupEntry (keyVarName key) entries of
                   Just (_, _, VRef nextKey) -> lookupByKey nextKey vt
                   Just (_, t, v)            -> (t, v)
                   Nothing ->
                       error ("Variavel '" ++ keyVarName key ++ "' nao encontrada no escopo alvo")
             Nothing ->
                 error ("Quadro de ativacao inexistente na profundidade " ++ show (keyFrameDepth key))

updateByKey :: VarKey -> Value -> VarTable -> Either String VarTable
updateByKey key newVal vt
    | keyStackId key /= activeStackId =
        Left ("Pilha de execucao inexistente: " ++ show (keyStackId key))
    | otherwise =
        newVal `seq`
        let frames = splitFrames vt
        in case findFrame (keyFrameDepth key) (keyScope key) frames of
             Just entries ->
                 case lookupEntry (keyVarName key) entries of
                   Just (_, _, VRef nextKey) -> updateByKey nextKey newVal vt
                   Just (_, targetType, _) -> do
                       (updatedType, coercedVal) <- assignWithNullPromotion targetType newVal
                       coercedVal `seq`
                           let updatedFrames = replaceFrame (keyFrameDepth key) (keyScope key)
                                                 (upsertEntry (keyVarName key, updatedType, coercedVal) entries) frames
                           in Right (rebuildVarTable updatedFrames)
                   Nothing ->
                       Left ("Variavel '" ++ keyVarName key ++ "' nao encontrada para atribuicao por referencia")
             Nothing ->
                 Left ("Quadro de ativacao inexistente na profundidade " ++ show (keyFrameDepth key))

var_search :: String -> ProgramState -> (String, Type, Value)
var_search name (vt, _, _, _) =
    let frames = splitFrames vt
    in case frames of
         [] -> error "Pilha de execucao vazia"
         ((_, _, topEntries):_) ->
             case lookupEntry name topEntries of
               Just (_, _, VRef key) ->
                   let (t, v) = lookupByKey key vt
                   in (name, t, v)
               Just (_, t, v) -> (name, t, v)
               Nothing ->
                   let (_, _, baseEntries) = last frames
                   in case lookupEntry name baseEntries of
                        Just (_, _, VRef key) ->
                            let (t, v) = lookupByKey key vt
                            in (name, t, v)
                        Just (_, t, v) -> (name, t, v)
                        Nothing        -> error ("Variavel nao declarada: " ++ name)

assignVar :: String -> Value -> ProgramState -> Either String ProgramState
assignVar name v (vt, ft, tt, act) =
    v `seq`
    let ((topDepth, topScope, topEntries):rest) = splitFrames vt
    in case lookupEntry name topEntries of
         Just (_, _, VRef targetKey) -> do
             newVt <- updateByKey targetKey v vt
             Right (newVt, ft, tt, act)
         Just (_, existingType, _) -> do
             (updatedType, coercedVal) <- assignWithNullPromotion existingType v
             coercedVal `seq`
                 let updatedFrames = (topDepth, topScope, upsertEntry (name, updatedType, coercedVal) topEntries) : rest
                 in Right (rebuildVarTable updatedFrames, ft, tt, act)
         Nothing ->
             let inferredType = getType v
             in inferredType `seq`
                let updatedFrames = (topDepth, topScope, upsertEntry (name, inferredType, v) topEntries) : rest
                in Right (rebuildVarTable updatedFrames, ft, tt, act)

mutateExistingVar :: String -> Value -> ProgramState -> Either String ProgramState
mutateExistingVar name v (vt, ft, tt, act) =
    v `seq`
    let frames = splitFrames vt
    in case frames of
         [] -> Left "Pilha de execucao vazia"
         ((topDepth, topScope, topEntries):rest) ->
             case lookupEntry name topEntries of
               Just (_, _, VRef targetKey) -> do
                   newVt <- updateByKey targetKey v vt
                   Right (newVt, ft, tt, act)
               Just (_, existingType, _) -> do
                   coercedVal <- coerceForTarget existingType v
                   coercedVal `seq`
                       let updatedFrames = (topDepth, topScope, upsertEntry (name, existingType, coercedVal) topEntries) : rest
                       in Right (rebuildVarTable updatedFrames, ft, tt, act)
               Nothing ->
                   case rest of
                     [] -> Left ("Variavel nao declarada: " ++ name)
                     _  ->
                         let (baseDepth, baseScope, baseEntries) = last frames
                         in case lookupEntry name baseEntries of
                              Just (_, existingType, _) -> do
                                  coercedVal <- coerceForTarget existingType v
                                  coercedVal `seq`
                                      let updatedFrames = replaceFrame baseDepth baseScope
                                                            (upsertEntry (name, existingType, coercedVal) baseEntries) frames
                                      in Right (rebuildVarTable updatedFrames, ft, tt, act)
                              Nothing -> Left ("Variavel nao declarada: " ++ name)

variable_insert :: (String, Type, Value) -> ProgramState -> ProgramState
variable_insert (name, _, v) s =
    case assignVar name v s of
      Right s'  -> s'
      Left err  -> error err

variable_update :: (String, Type, Value) -> ProgramState -> ProgramState
variable_update = variable_insert

bindLocalEntry :: VarEntry -> ProgramState -> ProgramState
bindLocalEntry entry (vt, ft, tt, act) =
    let ((topDepth, topScope, topEntries):rest) = splitFrames vt
        updatedFrames = (topDepth, topScope, upsertEntry entry topEntries) : rest
    in (rebuildVarTable updatedFrames, ft, tt, act)

pushFrame :: String -> ProgramState -> ProgramState
pushFrame funcName (vt, ft, tt, act) = ((frameMarker, UnitType, VString funcName) : vt, ft, tt, act)

popFrame :: ProgramState -> ProgramState
popFrame (vt, ft, tt, act) =
    let (_, rest) = break (\(n, _, _) -> n == frameMarker) vt
    in case rest of
         (_:below) -> (below, ft, tt, act)
         []        -> ([], ft, tt, act)

setReturnVal :: Value -> ProgramState -> ProgramState
setReturnVal val = val `seq` bindLocalEntry (returnMarker, getType val, val)

getReturnVal :: ProgramState -> Maybe Value
getReturnVal (vt, _, _, _) =
    let ((_, _, topEntries):_) = splitFrames vt
    in case lookupEntry returnMarker topEntries of
         Just (_, _, v) -> Just v
         Nothing        -> Nothing

-- Gerenciamento de funcoes e tipos de usuario
func_insert_checked :: FuncEntry -> ProgramState -> Either String ProgramState
func_insert_checked entry@(fName, _, _) (vt, ft, tt, act)
    | userTypeExists fName tt =
        Left ("Erro semantico: ja existe um tipo declarado com o nome '" ++ fName ++ "'")
    | otherwise =
        case lookupFunc fName ft of
          Just _  -> Left ("Erro semantico: subprograma '" ++ fName ++ "' ja declarado")
          Nothing -> Right (vt, ft ++ [entry], tt, act)

func_search :: String -> ProgramState -> FuncEntry
func_search fName (_, ft, _, _) =
    case lookupFunc fName ft of
      Just entry -> entry
      Nothing    -> error ("Subprograma nao declarado: " ++ fName)

lookupFunc :: String -> FuncTable -> Maybe FuncEntry
lookupFunc _ [] = Nothing
lookupFunc target (entry@(n, _, _):xs)
    | target == n = Just entry
    | otherwise   = lookupFunc target xs

type_insert_checked :: TypeDef -> ProgramState -> Either String ProgramState
type_insert_checked def@(tName, fieldDefs) (vt, ft, tt, act)
    | isPrimitiveTypeName tName =
        Left ("Erro semantico: nome reservado de tipo '" ++ tName ++ "'")
    | userTypeExists tName tt =
        Left ("Erro semantico: tipo '" ++ tName ++ "' ja declarado")
    | Just _ <- lookupFunc tName ft =
        Left ("Erro semantico: ja existe um subprograma declarado com o nome '" ++ tName ++ "'")
    | hasDuplicateFields (map fst fieldDefs) [] =
        Left ("Erro semantico: campos duplicados na definicao do tipo '" ++ tName ++ "'")
    | otherwise =
        Right (vt, ft, tt ++ [def], act)
  where
    hasDuplicateFields [] _ = False
    hasDuplicateFields (f:fs) seen
        | f `elem` seen = True
        | otherwise     = hasDuplicateFields fs (f : seen)

lookupTypeDef :: String -> TypeTable -> Maybe [FieldDef]
lookupTypeDef _ [] = Nothing
lookupTypeDef target ((n, fields):xs)
    | target == n = Just fields
    | otherwise   = lookupTypeDef target xs

record_create :: String -> [(String, Value)] -> TypeTable -> Either String Value
record_create typeName providedFields tt =
    case lookupTypeDef typeName tt of
      Nothing -> Left ("Tipo nao declarado: " ++ typeName)
      Just declaredFields -> do
          checkDuplicateProvided (map fst providedFields) []
          checkUnknownFields providedFields declaredFields
          orderedValues <- buildFields declaredFields
          Right (VRecord typeName orderedValues)
  where
    checkDuplicateProvided [] _ = Right ()
    checkDuplicateProvided (f:fs) seen
        | f `elem` seen = Left ("Campo '" ++ f ++ "' informado em duplicidade na construcao de " ++ typeName)
        | otherwise     = checkDuplicateProvided fs (f : seen)

    checkUnknownFields [] _ = Right ()
    checkUnknownFields ((f, _):fs) decls =
        case lookup f decls of
          Nothing -> Left ("Campo '" ++ f ++ "' nao existe no tipo " ++ typeName)
          Just _  -> checkUnknownFields fs decls

    buildFields [] = Right []
    buildFields ((fName, fType):fs) =
        case lookup fName providedFields of
          Just rawVal -> do
              coerced <- coerceForTarget fType rawVal
              rest <- buildFields fs
              Right ((fName, coerced) : rest)
          Nothing ->
              case fType of
                OptionalType _ -> do
                    rest <- buildFields fs
                    Right ((fName, VNull) : rest)
                UserType _ -> do
                    rest <- buildFields fs
                    Right ((fName, VNull) : rest)
                _ -> Left ("Campo obrigatorio '" ++ fName ++ "' ausente na construcao de " ++ typeName)

record_get :: Value -> String -> Either String Value
record_get (VRecord tName fields) fieldName =
    case lookup fieldName fields of
      Just val -> Right val
      Nothing  -> Left ("Campo '" ++ fieldName ++ "' nao encontrado no registro de tipo " ++ tName)
record_get VNull fieldName =
    Left ("Tentativa de acessar o campo '" ++ fieldName ++ "' em um valor null")
record_get other _ =
    Left ("Acesso por ponto exige um registro; recebido " ++ show (getType other))

record_update_checked :: Value -> String -> Value -> TypeTable -> Either String Value
record_update_checked (VRecord tName fields) fieldName newVal tt =
    case lookupTypeDef tName tt of
      Nothing -> Left ("Tipo de registro desconhecido: " ++ tName)
      Just fieldDefs ->
          case lookup fieldName fieldDefs of
            Nothing -> Left ("Campo '" ++ fieldName ++ "' nao existe no tipo " ++ tName)
            Just expectedType -> do
                coerced <- coerceForTarget expectedType newVal
                let updatedFields = map (\(fn, fv) -> if fn == fieldName then (fn, coerced) else (fn, fv)) fields
                Right (VRecord tName updatedFields)
record_update_checked VNull fieldName _ _ =
    Left ("Tentativa de modificar o campo '" ++ fieldName ++ "' em um valor null")
record_update_checked other _ _ _ =
    Left ("Atribuicao de campo exige um registro; recebido " ++ show (getType other))

getActive :: ProgramState -> Bool
getActive (_, _, _, act) = act

changeActive :: Bool -> ProgramState -> ProgramState
changeActive b (vt, ft, tt, _) = (vt, ft, tt, b)