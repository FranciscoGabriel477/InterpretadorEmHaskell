module State where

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
           | VRef VarKey
           deriving (Show)

instance Eq Value where
    (==) :: Value -> Value -> Bool
    (==) (VInt i1) (VInt i2)       = i1 Prelude.== i2
    (==) (VFloat f1) (VFloat f2)   = f1 Prelude.== f2
    (==) (VInt i1) (VFloat f2)     = fromIntegral i1 Prelude.== f2
    (==) (VFloat f1) (VInt i2)     = f1 Prelude.== fromIntegral i2
    (==) (VBool b1) (VBool b2)     = b1 Prelude.== b2
    (==) (VChar c1) (VChar c2)     = c1 Prelude.== c2
    (==) (VString s1) (VString s2) = s1 Prelude.== s2
    (==) (VList l1) (VList l2)     = l1 Prelude.== l2
    (==) (VRef k1) (VRef k2)       = k1 Prelude.== k2
    (==) Unit Unit                 = True
    (==) _ _                       = False

instance Ord Value where
    (<=) :: Value -> Value -> Bool
    (<=) (VInt i1) (VInt i2)       = i1 Prelude.<= i2
    (<=) (VFloat f1) (VFloat f2)   = f1 Prelude.<= f2
    (<=) (VInt i1) (VFloat f2)     = fromIntegral i1 Prelude.<= f2
    (<=) (VFloat f1) (VInt i2)     = f1 Prelude.<= fromIntegral i2
    (<=) (VChar c1) (VChar c2)     = c1 Prelude.<= c2
    (<=) (VString s1) (VString s2) = s1 Prelude.<= s2
    (<=) _ _                       = False

data Type = UnitType
          | IntType
          | FloatType
          | BoolType
          | CharType
          | StringType
          | ListType
          deriving (Eq, Show)

data ParamMode = ByVal | ByRef
               deriving (Eq, Show)

data Param = Param ParamMode String
           deriving (Eq, Show)

type VarEntry     = (String, Type, Value)
type VarTable     = [VarEntry]
type FuncEntry    = (String, [Param], [Token])
type FuncTable    = [FuncEntry]
type ProgramState = (VarTable, FuncTable, Bool)

initialState :: ProgramState
initialState = ([], [], False)

activeStackId :: Int
activeStackId = 0

frameMarker :: String
frameMarker = "$FRAME$"

returnMarker :: String
returnMarker = "$RETURN$"

getType :: Value -> Type
getType (VInt _)    = IntType
getType (VFloat _)  = FloatType
getType (VBool _)   = BoolType
getType (VChar _)   = CharType
getType (VString _) = StringType
getType (VList _)   = ListType
getType Unit        = UnitType
getType (VRef _)    = error "Descritor interno VRef nao possui tipo primitivo proprio"

calcOr :: [Value] -> Value
calcOr [] = VBool False
calcOr (x:xs) = let VBool b1 = x; VBool b2 = calcOr xs in VBool (b1 || b2)

calcAnd :: [Value] -> Value
calcAnd [] = VBool True
calcAnd (x:xs) = let VBool b1 = x; VBool b2 = calcAnd xs in VBool (b1 && b2)

calcSum :: [Value] -> Value
calcSum = foldl1 addVal
  where
    addVal (VInt r1) (VInt r2)     = VInt (r1 + r2)
    addVal (VFloat r1) (VFloat r2) = VFloat (r1 + r2)
    addVal (VInt r1) (VFloat r2)   = VFloat (fromIntegral r1 + r2)
    addVal (VFloat r1) (VInt r2)   = VFloat (r1 + fromIntegral r2)
    addVal _ _                     = error "Operacao '+' invalida para os tipos informados"

calcMinus :: [Value] -> Value
calcMinus = foldl1 subVal
  where
    subVal (VInt r1) (VInt r2)     = VInt (r1 - r2)
    subVal (VFloat r1) (VFloat r2) = VFloat (r1 - r2)
    subVal (VInt r1) (VFloat r2)   = VFloat (fromIntegral r1 - r2)
    subVal (VFloat r1) (VInt r2)   = VFloat (r1 - fromIntegral r2)
    subVal _ _                     = error "Operacao '-' invalida para os tipos informados"

calcProd :: [Value] -> Value
calcProd = foldl1 mulVal
  where
    mulVal (VInt r1) (VInt r2)     = VInt (r1 * r2)
    mulVal (VFloat r1) (VFloat r2) = VFloat (r1 * r2)
    mulVal (VInt r1) (VFloat r2)   = VFloat (fromIntegral r1 * r2)
    mulVal (VFloat r1) (VInt r2)   = VFloat (r1 * fromIntegral r2)
    mulVal _ _                     = error "Operacao '*' invalida para os tipos informados"

calcDiv :: [Value] -> Value
calcDiv = foldl1 divVal
  where
    divVal (VInt r1) (VInt r2)     = VFloat (fromIntegral r1 / fromIntegral r2)
    divVal (VFloat r1) (VFloat r2) = VFloat (r1 / r2)
    divVal (VInt r1) (VFloat r2)   = VFloat (fromIntegral r1 / r2)
    divVal (VFloat r1) (VInt r2)   = VFloat (r1 / fromIntegral r2)
    divVal _ _                     = error "Operacao '/' invalida para os tipos informados"

calcRem :: [Value] -> Value
calcRem = foldl1 remVal
  where
    remVal (VInt r1) (VInt r2)     = VInt (mod r1 r2)
    remVal (VFloat r1) (VInt r2)   = VInt (mod (round r1) r2)
    remVal (VInt r1) (VFloat r2)   = VInt (mod r1 (round r2))
    remVal (VFloat r1) (VFloat r2) = VInt (mod (round r1) (round r2))
    remVal _ _                     = error "Operacao '%' invalida para os tipos informados"

calcExp :: [Value] -> Value
calcExp = foldr1 expVal
  where
    expVal (VInt r1) (VInt r2)     = VInt (r1 ^ r2)
    expVal (VFloat r1) (VInt r2)   = VFloat (r1 ^ r2)
    expVal (VInt r1) (VFloat r2)   = VInt (r1 ^ round r2)
    expVal (VFloat r1) (VFloat r2) = VFloat (r1 ^ round r2)
    expVal _ _                     = error "Operacao '^' invalida para os tipos informados"

splitFrames :: VarTable -> [(Int, Scope, [VarEntry])]
splitFrames [] = [(0, GlobalScope, [])]
splitFrames vt =
    let (topEntries, rest) = break (\(n, _, _) -> n == frameMarker) vt
    in case rest of
         [] -> [(0, GlobalScope, topEntries)]
         ((_, _, VString scopeName) : below) ->
             let lowerFrames            = splitFrames below
                 (prevDepth, _, _)      = head lowerFrames
             in (prevDepth + 1, LocalScope scopeName, topEntries) : lowerFrames
         (_ : below) ->
             let lowerFrames            = splitFrames below
                 (prevDepth, _, _)      = head lowerFrames
             in (prevDepth + 1, LocalScope "", topEntries) : lowerFrames

rebuildVarTable :: [(Int, Scope, [VarEntry])] -> VarTable
rebuildVarTable []                           = []
rebuildVarTable [(_, _, entries)]            = entries
rebuildVarTable ((_, LocalScope s, entries):xs) =
    entries ++ (frameMarker, UnitType, VString s) : rebuildVarTable xs
rebuildVarTable ((_, GlobalScope, entries):xs) =
    entries ++ (frameMarker, UnitType, Unit) : rebuildVarTable xs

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

resolveVarKey :: String -> VarTable -> (VarKey, Type)
resolveVarKey name vt =
    let frames = splitFrames vt
    in case frames of
         [] -> error "Pilha de execucao vazia"
         ((topDepth, topScope, topEntries):_) ->
             case lookupEntry name topEntries of
               Just (_, t, VRef targetKey) -> (targetKey, t)
               Just (_, t, _)              -> (VarKey name topScope activeStackId topDepth, t)
               Nothing ->
                   let (baseDepth, baseScope, baseEntries) = last frames
                   in case lookupEntry name baseEntries of
                        Just (_, t, VRef targetKey) -> (targetKey, t)
                        Just (_, t, _)              -> (VarKey name baseScope activeStackId baseDepth, t)
                        Nothing                     -> error ("Variavel nao declarada: " ++ name)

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

updateByKey :: VarKey -> Type -> Value -> VarTable -> VarTable
updateByKey key t v vt
    | keyStackId key /= activeStackId =
        error ("Pilha de execucao inexistente: " ++ show (keyStackId key))
    | otherwise =
        let frames = splitFrames vt
        in case findFrame (keyFrameDepth key) (keyScope key) frames of
             Just entries ->
                 case lookupEntry (keyVarName key) entries of
                   Just (_, _, VRef nextKey) -> updateByKey nextKey t v vt
                   Just _ ->
                       let updatedFrames = replaceFrame (keyFrameDepth key) (keyScope key)
                                             (upsertEntry (keyVarName key, t, v) entries) frames
                       in rebuildVarTable updatedFrames
                   Nothing ->
                       error ("Variavel '" ++ keyVarName key ++ "' nao encontrada para atribuicao por referencia")
             Nothing ->
                 error ("Quadro de ativacao inexistente na profundidade " ++ show (keyFrameDepth key))

var_search :: String -> ProgramState -> (String, Type, Value)
var_search name (vt, _, _) =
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

variable_insert :: (String, Type, Value) -> ProgramState -> ProgramState
variable_insert (name, t, v) (vt, ft, act) =
    let frames@((topDepth, topScope, topEntries):rest) = splitFrames vt
    in case lookupEntry name topEntries of
         Just (_, _, VRef targetKey) ->
             (updateByKey targetKey t v vt, ft, act)
         Just _ ->
             let updatedFrames = (topDepth, topScope, upsertEntry (name, t, v) topEntries) : rest
             in (rebuildVarTable updatedFrames, ft, act)
         Nothing ->
             let updatedFrames = (topDepth, topScope, upsertEntry (name, t, v) topEntries) : rest
             in (rebuildVarTable updatedFrames, ft, act)

variable_update :: (String, Type, Value) -> ProgramState -> ProgramState
variable_update = variable_insert

bindLocalEntry :: VarEntry -> ProgramState -> ProgramState
bindLocalEntry entry (vt, ft, act) =
    let ((topDepth, topScope, topEntries):rest) = splitFrames vt
        updatedFrames = (topDepth, topScope, upsertEntry entry topEntries) : rest
    in (rebuildVarTable updatedFrames, ft, act)

pushFrame :: String -> ProgramState -> ProgramState
pushFrame funcName (vt, ft, act) = ((frameMarker, UnitType, VString funcName) : vt, ft, act)

popFrame :: ProgramState -> ProgramState
popFrame (vt, ft, act) =
    let (_, rest) = break (\(n, _, _) -> n == frameMarker) vt
    in case rest of
         (_:below) -> (below, ft, act)
         []        -> ([], ft, act)

setReturnVal :: Value -> ProgramState -> ProgramState
setReturnVal val = bindLocalEntry (returnMarker, getType val, val)

getReturnVal :: ProgramState -> Maybe Value
getReturnVal (vt, _, _) =
    let ((_, _, topEntries):_) = splitFrames vt
    in case lookupEntry returnMarker topEntries of
         Just (_, _, v) -> Just v
         Nothing        -> Nothing

func_insert :: FuncEntry -> ProgramState -> ProgramState
func_insert entry (vt, ft, act) = (vt, upsertFunc entry ft, act)
  where
    upsertFunc e [] = [e]
    upsertFunc e@(n1, _, _) (h@(n2, _, _):xs)
        | n1 == n2  = e : xs
        | otherwise = h : upsertFunc e xs

func_search :: String -> ProgramState -> FuncEntry
func_search fName (_, ft, _) =
    case lookupFunc fName ft of
      Just entry -> entry
      Nothing    -> error ("Subprograma nao declarado: " ++ fName)

lookupFunc :: String -> FuncTable -> Maybe FuncEntry
lookupFunc _ [] = Nothing
lookupFunc target (entry@(n, _, _):xs)
    | target == n = Just entry
    | otherwise   = lookupFunc target xs

getActive :: ProgramState -> Bool
getActive (_, _, act) = act

changeActive :: Bool -> ProgramState -> ProgramState
changeActive b (vt, ft, _) = (vt, ft, b)