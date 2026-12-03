module State where

import Control.Monad (foldM)
import Data.List (intercalate)
import Data.Maybe (isJust)
import Scanner (ErrorKind(..), Token)

data Scope = GlobalScope
           | LocalScope String
           deriving (Eq, Show)

data VarKey = VarKey
  { keyVarName    :: String
  , keyScope      :: Scope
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

type EvalResult a = Either (ErrorKind, String) a

initialState :: ProgramState
initialState = ([], [], [], False)

frameMarker :: String
frameMarker = "$FRAME$"

returnMarker :: String
returnMarker = "$RETURN$"

getType :: Value -> EvalResult Type
getType (VInt _)       = Right IntType
getType (VFloat _)     = Right FloatType
getType (VBool _)      = Right BoolType
getType (VChar _)      = Right CharType
getType (VString _)    = Right StringType
getType (VList _)      = Right ListType
getType VNull          = Right NullType
getType (VRecord tn _) = Right (UserType tn)
getType Unit           = Right UnitType
getType (VRef _)       = Left (ErroSemantico, "Descritor interno de referencia nao possui tipo primitivo proprio")

showTypeOf :: Value -> String
showTypeOf v = case getType v of
                 Right t -> show t
                 Left _  -> "RefType"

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

coerceForTarget :: Type -> Value -> EvalResult Value
coerceForTarget (OptionalType _) VNull = Right VNull
coerceForTarget (OptionalType innerType) val = coerceForTarget innerType val
coerceForTarget (UserType _) VNull = Right VNull
coerceForTarget targetType val = do
    actualType <- getType val
    if targetType == actualType
      then Right val
      else case (targetType, val) of
             (FloatType, VInt i) -> Right (VFloat (fromIntegral i))
             _ -> Left (ErroSemantico, "Incompatibilidade de tipos: esperado " ++ show targetType ++ ", recebido " ++ show actualType)

assignWithNullPromotion :: Type -> Value -> EvalResult (Type, Value)
assignWithNullPromotion NullType val = do
    t <- getType val
    case t of
      NullType    -> Right (NullType, VNull)
      UserType tn -> Right (OptionalType (UserType tn), val)
      otherType   -> Left (ErroSemantico, "Incompatibilidade de tipos: esperado NullType, recebido " ++ show otherType)
assignWithNullPromotion targetType val = do
    coercedVal <- coerceForTarget targetType val
    Right (targetType, coercedVal)

calcNot :: Value -> EvalResult Value
calcNot (VBool b) = Right (VBool (not b))
calcNot other     = Left (ErroSemantico, "Operador 'not' requer operando booleano; recebido " ++ showTypeOf other)

calcOr :: [Value] -> EvalResult Value
calcOr [] = Right (VBool False)
calcOr (VBool b1 : xs) = do
    res <- calcOr xs
    case res of
      VBool b2 -> Right (VBool (b1 || b2))
      other    -> Left (ErroSemantico, "Operador 'or' requer operandos booleanos; recebido " ++ showTypeOf other)
calcOr (other : _) =
    Left (ErroSemantico, "Operador 'or' requer operandos booleanos; recebido " ++ showTypeOf other)

calcAnd :: [Value] -> EvalResult Value
calcAnd [] = Right (VBool True)
calcAnd (VBool b1 : xs) = do
    res <- calcAnd xs
    case res of
      VBool b2 -> Right (VBool (b1 && b2))
      other    -> Left (ErroSemantico, "Operador 'and' requer operandos booleanos; recebido " ++ showTypeOf other)
calcAnd (other : _) =
    Left (ErroSemantico, "Operador 'and' requer operandos booleanos; recebido " ++ showTypeOf other)

calcSum :: [Value] -> EvalResult Value
calcSum []     = Left (ErroSemantico, "Expressao de soma vazia")
calcSum (v:vs) = foldM addVal v vs
  where
    addVal (VInt r1) (VInt r2)     = Right (VInt (r1 + r2))
    addVal (VFloat r1) (VFloat r2) = Right (VFloat (r1 + r2))
    addVal (VInt r1) (VFloat r2)   = Right (VFloat (fromIntegral r1 + r2))
    addVal (VFloat r1) (VInt r2)   = Right (VFloat (r1 + fromIntegral r2))
    addVal v1 v2 =
        Left (ErroSemantico, "Operacao '+' invalida entre " ++ showTypeOf v1 ++ " e " ++ showTypeOf v2)

calcMinus :: [Value] -> EvalResult Value
calcMinus []     = Left (ErroSemantico, "Expressao de subtracao vazia")
calcMinus (v:vs) = foldM subVal v vs
  where
    subVal (VInt r1) (VInt r2)     = Right (VInt (r1 - r2))
    subVal (VFloat r1) (VFloat r2) = Right (VFloat (r1 - r2))
    subVal (VInt r1) (VFloat r2)   = Right (VFloat (fromIntegral r1 - r2))
    subVal (VFloat r1) (VInt r2)   = Right (VFloat (r1 - fromIntegral r2))
    subVal v1 v2 =
        Left (ErroSemantico, "Operacao '-' invalida entre " ++ showTypeOf v1 ++ " e " ++ showTypeOf v2)

calcProd :: [Value] -> EvalResult Value
calcProd []     = Left (ErroSemantico, "Expressao de multiplicacao vazia")
calcProd (v:vs) = foldM mulVal v vs
  where
    mulVal (VInt r1) (VInt r2)     = Right (VInt (r1 * r2))
    mulVal (VFloat r1) (VFloat r2) = Right (VFloat (r1 * r2))
    mulVal (VInt r1) (VFloat r2)   = Right (VFloat (fromIntegral r1 * r2))
    mulVal (VFloat r1) (VInt r2)   = Right (VFloat (r1 * fromIntegral r2))
    mulVal v1 v2 =
        Left (ErroSemantico, "Operacao '*' invalida entre " ++ showTypeOf v1 ++ " e " ++ showTypeOf v2)

calcDiv :: [Value] -> EvalResult Value
calcDiv []     = Left (ErroSemantico, "Expressao de divisao vazia")
calcDiv (v:vs) = foldM divVal v vs
  where
    divVal _ (VInt 0)              = Left (ErroExecucao, "Divisao por zero")
    divVal _ (VFloat 0.0)          = Left (ErroExecucao, "Divisao por zero")
    divVal (VInt r1) (VInt r2)     = Right (VFloat (fromIntegral r1 / fromIntegral r2))
    divVal (VFloat r1) (VFloat r2) = Right (VFloat (r1 / r2))
    divVal (VInt r1) (VFloat r2)   = Right (VFloat (fromIntegral r1 / r2))
    divVal (VFloat r1) (VInt r2)   = Right (VFloat (r1 / fromIntegral r2))
    divVal v1 v2 =
        Left (ErroSemantico, "Operacao '/' invalida entre " ++ showTypeOf v1 ++ " e " ++ showTypeOf v2)

calcRem :: [Value] -> EvalResult Value
calcRem []     = Left (ErroSemantico, "Expressao de modulo vazia")
calcRem (v:vs) = foldM remVal v vs
  where
    remVal _ (VInt 0)          = Left (ErroExecucao, "Modulo por zero")
    remVal (VInt r1) (VInt r2) = Right (VInt (mod r1 r2))
    remVal v1 v2 =
        Left (ErroSemantico, "Operacao '%' requer operandos inteiros; recebido " ++ showTypeOf v1 ++ " e " ++ showTypeOf v2)

calcExp :: [Value] -> EvalResult Value
calcExp []     = Left (ErroSemantico, "Expressao de exponenciacao vazia")
calcExp [v]    = Right v
calcExp (v:vs) = do
    r <- calcExp vs
    expVal v r
  where
    expVal (VInt r1) (VInt r2)
        | r2 < 0    = Left (ErroExecucao, "Expoente negativo nao suportado para potencia inteira")
        | otherwise = Right (VInt (r1 ^ r2))
    expVal (VFloat r1) (VInt r2)   = Right (VFloat (r1 ^^ r2))
    expVal (VInt r1) (VFloat r2)   = Right (VFloat (fromIntegral r1 ** r2))
    expVal (VFloat r1) (VFloat r2) = Right (VFloat (r1 ** r2))
    expVal v1 v2 =
        Left (ErroSemantico, "Operacao '^' invalida entre " ++ showTypeOf v1 ++ " e " ++ showTypeOf v2)

compareValues :: String -> Value -> Value -> EvalResult Ordering
compareValues _ (VInt a) (VInt b)       = Right (compare a b)
compareValues _ (VFloat a) (VFloat b)   = Right (compare a b)
compareValues _ (VInt a) (VFloat b)     = Right (compare (fromIntegral a) b)
compareValues _ (VFloat a) (VInt b)     = Right (compare a (fromIntegral b))
compareValues _ (VChar a) (VChar b)     = Right (compare a b)
compareValues _ (VString a) (VString b) = Right (compare a b)
compareValues op v1 v2 =
    Left (ErroSemantico, "Operacao relacional '" ++ op ++ "' invalida entre tipos incompativeis: "
          ++ showTypeOf v1 ++ " e " ++ showTypeOf v2)

equalValues :: String -> Value -> Value -> EvalResult Bool
equalValues _ (VInt a) (VInt b)           = Right (a == b)
equalValues _ (VFloat a) (VFloat b)       = Right (a == b)
equalValues _ (VInt a) (VFloat b)         = Right (fromIntegral a == b)
equalValues _ (VFloat a) (VInt b)         = Right (a == fromIntegral b)
equalValues _ (VBool a) (VBool b)         = Right (a == b)
equalValues _ (VChar a) (VChar b)         = Right (a == b)
equalValues _ (VString a) (VString b)     = Right (a == b)
equalValues _ VNull VNull                 = Right True
equalValues _ VNull (VRecord _ _)         = Right False
equalValues _ (VRecord _ _) VNull         = Right False
equalValues op (VRecord t1 f1) (VRecord t2 f2)
    | t1 /= t2 || length f1 /= length f2 = Right False
    | otherwise = equalFields f1 f2
  where
    equalFields [] [] = Right True
    equalFields ((k1, v1):xs) ((k2, v2):ys)
        | k1 /= k2  = Right False
        | otherwise = do
            eqVal <- equalValues op v1 v2
            if eqVal then equalFields xs ys else Right False
    equalFields _ _ = Right False
equalValues op (VList l1) (VList l2)      = equalLists l1 l2
  where
    equalLists [] []         = Right True
    equalLists (x:xs) (y:ys) = do
        eqHead <- equalValues op x y
        if eqHead then equalLists xs ys else Right False
    equalLists _ _           = Right False
equalValues _ Unit Unit                   = Right True
equalValues op v1 v2 =
    Left (ErroSemantico, "Operacao '" ++ op ++ "' invalida entre tipos incompativeis: "
          ++ showTypeOf v1 ++ " e " ++ showTypeOf v2)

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

resolveVarKey :: String -> VarTable -> EvalResult (VarKey, Type)
resolveVarKey name vt =
    let frames = splitFrames vt
    in case frames of
         [] -> Left (ErroExecucao, "Pilha de execucao vazia")
         ((topDepth, topScope, topEntries):_) ->
             case lookupEntry name topEntries of
               Just (_, t, VRef targetKey) -> Right (targetKey, t)
               Just (_, t, _)              -> Right (VarKey name topScope topDepth, t)
               Nothing ->
                   let (baseDepth, baseScope, baseEntries) = last frames
                   in case lookupEntry name baseEntries of
                        Just (_, t, VRef targetKey) -> Right (targetKey, t)
                        Just (_, t, _)              -> Right (VarKey name baseScope baseDepth, t)
                        Nothing                     -> Left (ErroSemantico, "Variavel nao declarada: '" ++ name ++ "'")

lookupByKey :: VarKey -> VarTable -> EvalResult (Type, Value)
lookupByKey key vt =
    let frames = splitFrames vt
    in case findFrame (keyFrameDepth key) (keyScope key) frames of
         Just entries ->
             case lookupEntry (keyVarName key) entries of
               Just (_, _, VRef nextKey) -> lookupByKey nextKey vt
               Just (_, t, v)            -> Right (t, v)
               Nothing ->
                   Left (ErroExecucao, "Variavel '" ++ keyVarName key ++ "' nao encontrada no escopo de referencia")
         Nothing ->
             Left (ErroExecucao, "Quadro de ativacao inexistente na profundidade " ++ show (keyFrameDepth key))

updateByKey :: VarKey -> Value -> VarTable -> EvalResult VarTable
updateByKey key newVal vt =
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
                   Left (ErroExecucao, "Variavel '" ++ keyVarName key ++ "' nao encontrada para atribuicao por referencia")
         Nothing ->
             Left (ErroExecucao, "Quadro de ativacao inexistente na profundidade " ++ show (keyFrameDepth key))

var_search :: String -> ProgramState -> EvalResult (String, Type, Value)
var_search name (vt, _, _, _) =
    let frames = splitFrames vt
    in case frames of
         [] -> Left (ErroExecucao, "Pilha de execucao vazia")
         ((_, _, topEntries):_) ->
             case lookupEntry name topEntries of
               Just (_, _, VRef key) -> do
                   (t, v) <- lookupByKey key vt
                   Right (name, t, v)
               Just (_, t, v) -> Right (name, t, v)
               Nothing ->
                   let (_, _, baseEntries) = last frames
                   in case lookupEntry name baseEntries of
                        Just (_, _, VRef key) -> do
                            (t, v) <- lookupByKey key vt
                            Right (name, t, v)
                        Just (_, t, v) -> Right (name, t, v)
                        Nothing        -> Left (ErroSemantico, "Variavel nao declarada: '" ++ name ++ "'")

assignVar :: String -> Value -> ProgramState -> EvalResult ProgramState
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
         Nothing -> do
             inferredType <- getType v
             inferredType `seq`
                 let updatedFrames = (topDepth, topScope, upsertEntry (name, inferredType, v) topEntries) : rest
                 in Right (rebuildVarTable updatedFrames, ft, tt, act)

mutateExistingVar :: String -> Value -> ProgramState -> EvalResult ProgramState
mutateExistingVar name v (vt, ft, tt, act) =
    v `seq`
    let frames = splitFrames vt
    in case frames of
         [] -> Left (ErroExecucao, "Pilha de execucao vazia")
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
                     [] -> Left (ErroSemantico, "Variavel nao declarada: '" ++ name ++ "'")
                     _  ->
                         let (baseDepth, baseScope, baseEntries) = last frames
                         in case lookupEntry name baseEntries of
                              Just (_, existingType, _) -> do
                                  coercedVal <- coerceForTarget existingType v
                                  coercedVal `seq`
                                      let updatedFrames = replaceFrame baseDepth baseScope
                                                            (upsertEntry (name, existingType, coercedVal) baseEntries) frames
                                      in Right (rebuildVarTable updatedFrames, ft, tt, act)
                              Nothing -> Left (ErroSemantico, "Variavel nao declarada: '" ++ name ++ "'")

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

setReturnVal :: Value -> ProgramState -> EvalResult ProgramState
setReturnVal val s = do
    t <- getType val
    Right (val `seq` bindLocalEntry (returnMarker, t, val) s)

getReturnVal :: ProgramState -> Maybe Value
getReturnVal (vt, _, _, _) =
    let ((_, _, topEntries):_) = splitFrames vt
    in case lookupEntry returnMarker topEntries of
         Just (_, _, v) -> Just v
         Nothing        -> Nothing

hasReturned :: ProgramState -> Bool
hasReturned = isJust . getReturnVal

func_insert_checked :: FuncEntry -> ProgramState -> EvalResult ProgramState
func_insert_checked entry@(fName, _, _) (vt, ft, tt, act)
    | userTypeExists fName tt =
        Left (ErroSemantico, "Ja existe um tipo declarado com o nome '" ++ fName ++ "'")
    | otherwise =
        case lookupFunc fName ft of
          Just _  -> Left (ErroSemantico, "Subprograma '" ++ fName ++ "' ja declarado")
          Nothing -> Right (vt, ft ++ [entry], tt, act)

func_search :: String -> ProgramState -> EvalResult FuncEntry
func_search fName (_, ft, _, _) =
    case lookupFunc fName ft of
      Just entry -> Right entry
      Nothing    -> Left (ErroSemantico, "Subprograma nao declarado: '" ++ fName ++ "'")

lookupFunc :: String -> FuncTable -> Maybe FuncEntry
lookupFunc _ [] = Nothing
lookupFunc target (entry@(n, _, _):xs)
    | target == n = Just entry
    | otherwise   = lookupFunc target xs

type_insert_checked :: TypeDef -> ProgramState -> EvalResult ProgramState
type_insert_checked def@(tName, fieldDefs) (vt, ft, tt, act)
    | isPrimitiveTypeName tName =
        Left (ErroSemantico, "Nome reservado de tipo: '" ++ tName ++ "'")
    | userTypeExists tName tt =
        Left (ErroSemantico, "Tipo '" ++ tName ++ "' ja declarado")
    | Just _ <- lookupFunc tName ft =
        Left (ErroSemantico, "Ja existe um subprograma declarado com o nome '" ++ tName ++ "'")
    | hasDuplicateFields (map fst fieldDefs) [] =
        Left (ErroSemantico, "Campos duplicados na definicao do tipo '" ++ tName ++ "'")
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

record_create :: String -> [(String, Value)] -> TypeTable -> EvalResult Value
record_create typeName providedFields tt =
    case lookupTypeDef typeName tt of
      Nothing -> Left (ErroSemantico, "Tipo nao declarado: '" ++ typeName ++ "'")
      Just declaredFields -> do
          checkDuplicateProvided (map fst providedFields) []
          checkUnknownFields providedFields declaredFields
          orderedValues <- buildFields declaredFields
          Right (VRecord typeName orderedValues)
  where
    checkDuplicateProvided [] _ = Right ()
    checkDuplicateProvided (f:fs) seen
        | f `elem` seen = Left (ErroSemantico, "Campo '" ++ f ++ "' informado em duplicidade na construcao de '" ++ typeName ++ "'")
        | otherwise     = checkDuplicateProvided fs (f : seen)

    checkUnknownFields [] _ = Right ()
    checkUnknownFields ((f, _):fs) decls =
        case lookup f decls of
          Nothing -> Left (ErroSemantico, "Campo '" ++ f ++ "' nao existe no tipo '" ++ typeName ++ "'")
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
                _ -> Left (ErroSemantico, "Campo obrigatorio '" ++ fName ++ "' ausente na construcao de '" ++ typeName ++ "'")

record_get :: Value -> String -> EvalResult Value
record_get (VRecord tName fields) fieldName =
    case lookup fieldName fields of
      Just val -> Right val
      Nothing  -> Left (ErroSemantico, "Campo '" ++ fieldName ++ "' nao encontrado no registro de tipo '" ++ tName ++ "'")
record_get VNull fieldName =
    Left (ErroExecucao, "Tentativa de acessar o campo '" ++ fieldName ++ "' em uma referencia nula (null)")
record_get other _ =
    Left (ErroSemantico, "Acesso por ponto exige um registro; recebido " ++ showTypeOf other)

record_update_checked :: Value -> String -> Value -> TypeTable -> EvalResult Value
record_update_checked (VRecord tName fields) fieldName newVal tt =
    case lookupTypeDef tName tt of
      Nothing -> Left (ErroSemantico, "Tipo de registro desconhecido: '" ++ tName ++ "'")
      Just fieldDefs ->
          case lookup fieldName fieldDefs of
            Nothing -> Left (ErroSemantico, "Campo '" ++ fieldName ++ "' nao existe no tipo '" ++ tName ++ "'")
            Just expectedType -> do
                coerced <- coerceForTarget expectedType newVal
                let updatedFields = map (\(fn, fv) -> if fn == fieldName then (fn, coerced) else (fn, fv)) fields
                Right (VRecord tName updatedFields)
record_update_checked VNull fieldName _ _ =
    Left (ErroExecucao, "Tentativa de modificar o campo '" ++ fieldName ++ "' em uma referencia nula (null)")
record_update_checked other _ _ _ =
    Left (ErroSemantico, "Atribuicao de campo exige um registro; recebido " ++ showTypeOf other)

getActive :: ProgramState -> Bool
getActive (_, _, _, act) = act

changeActive :: Bool -> ProgramState -> ProgramState
changeActive b (vt, ft, tt, _) = (vt, ft, tt, b)