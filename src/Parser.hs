{- HLINT ignore "Redundant lambda" -}
module Main (main) where

import Scanner
import State
import Text.Parsec
import ParserToken
import Control.Monad.IO.Class (MonadIO(liftIO))
import System.Environment (getArgs)
import Data.Maybe (fromMaybe)

data CallArg = ArgExpr ([Token], Value)
             | ArgRef [Token] String

program :: ParsecT [Token] ProgramState IO [Token]
program = do
            updateState (changeActive True)
            items <- many topLevelItem
            eof
            (_, funcTable, _) <- getState
            case lookupFunc "main" funcTable of
              Just _  -> do
                           _ <- invokeFunction "main" []
                           return ()
              Nothing -> return ()
            s <- getState
            liftIO (print s)
            return (concat items)

topLevelItem :: ParsecT [Token] ProgramState IO [Token]
topLevelItem = funcDecl <|> stmt

funcDecl :: ParsecT [Token] ProgramState IO [Token]
funcDecl = do
              ft <- funcToken
              idTok <- idToken
              (paramTokens, params) <- funcParams

              let Token _ (Id funcName) = idTok
              activeBefore <- checkActive
              updateState (changeActive False)
              sts <- stmts
              updateState (func_insert (funcName, params, sts))
              updateState (changeActive activeBefore)
              return (ft : idTok : paramTokens ++ sts)

funcParams :: ParsecT [Token] ProgramState IO ([Token], [Param])
funcParams = do
                p1 <- leftParentesisToken
                (paramTokens, params) <- paramList <|> return ([], [])
                p2 <- rightParentesisToken
                return (p1 : paramTokens ++ [p2], params)

paramList :: ParsecT [Token] ProgramState IO ([Token], [Param])
paramList = do
               (toks1, p1) <- singleParam
               rest <- many (do
                               co <- commaToken
                               (toksN, pN) <- singleParam
                               return (co : toksN, pN))
               return (toks1 ++ concatMap fst rest, p1 : map snd rest)

singleParam :: ParsecT [Token] ProgramState IO ([Token], Param)
singleParam = (do
                 rt <- refToken
                 idTok <- idToken
                 let Token _ (Id paramName) = idTok
                 return ([rt, idTok], Param ByRef paramName))
              <|>
              (do
                 idTok <- idToken
                 let Token _ (Id paramName) = idTok
                 return ([idTok], Param ByVal paramName))

stmts :: ParsecT [Token] ProgramState IO [Token]
stmts = do
           st <- stmt
           rest <- stmts <|> return []
           return (st ++ rest)

stmt :: ParsecT [Token] ProgramState IO [Token]
stmt = (try indexedAssignment)
        <|> (try assignment)
        <|> loop
        <|> decision
        <|> (do
              rt <- returnStmt
              return (fst rt))
        <|> (try (do
                    inc <- increment
                    return (fst inc)))
        <|> (try (do
                    dec <- decrement
                    return (fst dec)))
        <|> (try (do
                    fc <- functionCall
                    return (fst fc)))
        <|> printp
        <|> input

assignment :: ParsecT [Token] ProgramState IO [Token]
assignment = do
          ida <- idToken
          as <- assignToken
          expRes <- expression

          active <- checkActive
          if active then do
              let Token _ (Id varName) = ida
              updateState (variable_insert (varName, getType (snd expRes), snd expRes))
          else return ()
          return (ida : as : fst expRes)

indexedAssignment :: ParsecT [Token] ProgramState IO [Token]
indexedAssignment = do
          ida <- idToken
          (accTokens, indices) <- access
          as <- assignToken
          expRes <- expression

          active <- checkActive
          if active then do
              s <- getState
              let Token _ (Id varName) = ida
              let (_, _, baseVal) = var_search varName s
              case writeIndexed baseVal indices (snd expRes) of
                Right updatedVal -> updateState (variable_insert (varName, getType updatedVal, updatedVal))
                Left errMsg      -> fail errMsg
          else return ()
          return (ida : accTokens ++ as : fst expRes)

loop :: ParsecT [Token] ProgramState IO [Token]
loop = do
          wt <- whileToken
          condRes <- expression
          dt <- doToken
          activeStart <- checkActive
          if not activeStart then do
              bodyTokens <- stmts
              ew <- endWhileToken
              return (wt : fst condRes ++ dt : bodyTokens ++ [ew])
          else
              case snd condRes of
                VBool False -> do
                    updateState (changeActive False)
                    bodyTokens <- stmts
                    ew <- endWhileToken
                    updateState (changeActive True)
                    return (wt : fst condRes ++ dt : bodyTokens ++ [ew])
                VBool True -> do
                    bodyTokens <- stmts
                    ew <- endWhileToken
                    afterLoopInput <- getInput
                    runLoop (fst condRes) bodyTokens afterLoopInput
                    return (wt : fst condRes ++ dt : bodyTokens ++ [ew])
                _ -> fail "Condicao do 'while' deve ser booleana"
  where
    runLoop condTokens bodyTokens afterLoopInput = do
        s <- getState
        case getReturnVal s of
          Just _  -> setInput afterLoopInput
          Nothing -> do
              setInput condTokens
              (_, nextCond) <- expression
              eof
              case nextCond of
                VBool True -> do
                    setInput bodyTokens
                    _ <- stmts
                    eof
                    runLoop condTokens bodyTokens afterLoopInput
                VBool False -> setInput afterLoopInput
                _           -> fail "Condicao do 'while' deve ser booleana"

decision :: ParsecT [Token] ProgramState IO [Token]
decision = do
            ift <- ifToken
            expRes <- expression
            tt <- thenToken
            activeStart <- checkActive
            if activeStart then
                case snd expRes of
                  VBool vb -> updateState (changeActive vb)
                  _        -> fail "Condicao do 'if' deve ser booleana"
            else return ()
            sts <- stmts
            eif <- many (do
                           eift <- elseIfToken
                           active <- checkActive
                           let ok = activeStart && not active
                           updateState (changeActive ok)
                           expElif <- expression
                           if ok then
                               case snd expElif of
                                 VBool vb -> updateState (changeActive vb)
                                 _        -> fail "Condicao do 'elif' deve ser booleana"
                           else return ()
                           stsElif <- stmts
                           active2 <- checkActive
                           if active2 then return ()
                           else updateState (changeActive active)
                           return (eift : fst expElif ++ stsElif))
            elseBranch <- (do
                             et <- elseToken
                             active <- checkActive
                             updateState (changeActive (activeStart && not active))
                             stsElse <- stmts
                             return (et : stsElse))
                          <|> return []
            ei <- endIfToken
            sEnd <- getState
            case getReturnVal sEnd of
              Just _  -> return ()
              Nothing -> updateState (changeActive activeStart)
            return (ift : fst expRes ++ tt : sts ++ concat eif ++ elseBranch ++ [ei])

returnStmt :: ParsecT [Token] ProgramState IO ([Token], Value)
returnStmt = do
               rt <- returnToken
               expRes <- expression
               active <- checkActive
               if active then do
                   updateState (setReturnVal (snd expRes))
                   updateState (changeActive False)
               else return ()
               return (rt : fst expRes, snd expRes)

printp :: ParsecT [Token] ProgramState IO [Token]
printp = do
            pt <- printToken
            expRes <- expression
            active <- checkActive
            if active then do
                let (_, v) = expRes
                case v of
                    VInt a    -> liftIO (Prelude.print a)
                    VFloat a  -> liftIO (Prelude.print a)
                    VChar a   -> liftIO (Prelude.print a)
                    VBool a   -> liftIO (Prelude.print a)
                    VString a -> liftIO (Prelude.print a)
                    VList a   -> liftIO (Prelude.print a)
                    VRef k    -> liftIO (Prelude.print k)
                    Unit      -> liftIO (Prelude.print ())
            else return ()
            return (pt : fst expRes)

input :: ParsecT [Token] ProgramState IO [Token]
input = do
          inp <- inputToken
          lp <- leftParentesisToken
          idTok <- idToken
          c <- commaToken
          ty <- typeToken
          rp <- rightParentesisToken

          active <- checkActive
          if active then
            let Token _ (Type typeT) = ty
                Token _ (Id varName) = idTok in
            do
              v <- liftIO getLine
              case typeT of
                "int"    -> updateState (variable_update (varName, IntType, VInt (read v)))
                "float"  -> updateState (variable_update (varName, FloatType, VFloat (read v)))
                "char"   -> updateState (variable_update (varName, CharType, VChar (read v)))
                "string" -> updateState (variable_update (varName, StringType, VString v))
                "bool"   -> updateState (variable_update (varName, BoolType, VBool (read v)))
                _        -> fail ("Tipo invalido em input: " ++ typeT)
          else return ()
          return (inp : lp : idTok : c : ty : [rp])

increment :: ParsecT [Token] ProgramState IO ([Token], Value)
increment = (do
               it <- incrementToken
               idt <- idToken
               applyInc idt
               return ([it, idt], Unit))
            <|>
            (do
               idt <- idToken
               it <- incrementToken
               applyInc idt
               return ([idt, it], Unit))
  where
    applyInc (Token _ (Id varName)) = do
        active <- checkActive
        if active then do
            s <- getState
            let (_, _, val) = var_search varName s
            case val of
                VInt n -> updateState (variable_insert (varName, IntType, VInt (n + 1)))
                _      -> fail "Operador '++' requer variavel inteira"
        else return ()
    applyInc _ = return ()

decrement :: ParsecT [Token] ProgramState IO ([Token], Value)
decrement = (do
               dt <- decrementToken
               idt <- idToken
               applyDec idt
               return ([dt, idt], Unit))
            <|>
            (do
               idt <- idToken
               dt <- decrementToken
               applyDec idt
               return ([idt, dt], Unit))
  where
    applyDec (Token _ (Id varName)) = do
        active <- checkActive
        if active then do
            s <- getState
            let (_, _, val) = var_search varName s
            case val of
                VInt n -> updateState (variable_insert (varName, IntType, VInt (n - 1)))
                _      -> fail "Operador '--' requer variavel inteira"
        else return ()
    applyDec _ = return ()

expression :: ParsecT [Token] ProgramState IO ([Token], Value)
expression = do
  t1 <- termAnd
  rest <- many (do
                  op <- orToken
                  t2 <- termAnd
                  return (op : fst t2, snd t2))
  let tokensRest = concatMap fst rest
  active <- checkActive
  let resultValue = if active then
                      case rest of
                        [] -> snd t1
                        _  -> calcOr (snd t1 : map snd rest)
                    else Unit
  return (fst t1 ++ tokensRest, resultValue)

termAnd :: ParsecT [Token] ProgramState IO ([Token], Value)
termAnd = do
  t1 <- termLess
  rest <- many (do
                  op <- andToken
                  t2 <- termLess
                  return (op : fst t2, snd t2))
  let tokensRest = concatMap fst rest
  active <- checkActive
  let resultValue = if active then
                      case rest of
                        [] -> snd t1
                        _  -> calcAnd (snd t1 : map snd rest)
                    else Unit
  return (fst t1 ++ tokensRest, resultValue)

termLess :: ParsecT [Token] ProgramState IO ([Token], Value)
termLess = (try (do
  t1 <- termLessEq
  op <- lessToken
  t2 <- termLessEq
  active <- checkActive
  let resultValue = if active then VBool (snd t1 < snd t2) else Unit
  return (fst t1 ++ op : fst t2, resultValue)))
  <|> termLessEq

termLessEq :: ParsecT [Token] ProgramState IO ([Token], Value)
termLessEq = (try (do
  t1 <- termGreater
  op <- lessEqToken
  t2 <- termGreater
  active <- checkActive
  let resultValue = if active then VBool (snd t1 <= snd t2) else Unit
  return (fst t1 ++ op : fst t2, resultValue)))
  <|> termGreater

termGreater :: ParsecT [Token] ProgramState IO ([Token], Value)
termGreater = (try (do
  t1 <- termGreaterEq
  op <- greaterToken
  t2 <- termGreaterEq
  active <- checkActive
  let resultValue = if active then VBool (snd t1 > snd t2) else Unit
  return (fst t1 ++ op : fst t2, resultValue)))
  <|> termGreaterEq

termGreaterEq :: ParsecT [Token] ProgramState IO ([Token], Value)
termGreaterEq = (try (do
  t1 <- termEqual
  op <- greaterEqToken
  t2 <- termEqual
  active <- checkActive
  let resultValue = if active then VBool (snd t1 >= snd t2) else Unit
  return (fst t1 ++ op : fst t2, resultValue)))
  <|> termEqual

termEqual :: ParsecT [Token] ProgramState IO ([Token], Value)
termEqual = (try (do
  t1 <- termPlus
  op <- equalToken
  t2 <- termPlus
  active <- checkActive
  let resultValue = if active then VBool (snd t1 == snd t2) else Unit
  return (fst t1 ++ op : fst t2, resultValue)))
  <|> termPlus

termPlus :: ParsecT [Token] ProgramState IO ([Token], Value)
termPlus = do
  t1 <- termMinus
  rest <- many (do
                  op <- plusToken
                  t2 <- termMinus
                  return (op : fst t2, snd t2))
  let tokensRest = concatMap fst rest
  active <- checkActive
  let resultValue = if active then
                      case rest of
                        [] -> snd t1
                        _  -> calcSum (snd t1 : map snd rest)
                    else Unit
  return (fst t1 ++ tokensRest, resultValue)

termMinus :: ParsecT [Token] ProgramState IO ([Token], Value)
termMinus = do
  t1 <- termTimes
  rest <- many (do
                  op <- minusToken
                  t2 <- termTimes
                  return (op : fst t2, snd t2))
  let tokensRest = concatMap fst rest
  active <- checkActive
  let resultValue = if active then
                      case rest of
                        [] -> snd t1
                        _  -> calcMinus (snd t1 : map snd rest)
                    else Unit
  return (fst t1 ++ tokensRest, resultValue)

termTimes :: ParsecT [Token] ProgramState IO ([Token], Value)
termTimes = do
  t1 <- termDivision
  rest <- many (do
                  op <- timesToken
                  t2 <- termDivision
                  return (op : fst t2, snd t2))
  let tokensRest = concatMap fst rest
  active <- checkActive
  let resultValue = if active then
                      case rest of
                        [] -> snd t1
                        _  -> calcProd (snd t1 : map snd rest)
                    else Unit
  return (fst t1 ++ tokensRest, resultValue)

termDivision :: ParsecT [Token] ProgramState IO ([Token], Value)
termDivision = do
  t1 <- termRemainder
  rest <- many (do
                  op <- divideToken
                  t2 <- termRemainder
                  return (op : fst t2, snd t2))
  let tokensRest = concatMap fst rest
  active <- checkActive
  let resultValue = if active then
                      case rest of
                        [] -> snd t1
                        _  -> calcDiv (snd t1 : map snd rest)
                    else Unit
  return (fst t1 ++ tokensRest, resultValue)

termRemainder :: ParsecT [Token] ProgramState IO ([Token], Value)
termRemainder = do
  t1 <- termExponential
  rest <- many (do
                  op <- remainderToken
                  t2 <- termExponential
                  return (op : fst t2, snd t2))
  let tokensRest = concatMap fst rest
  active <- checkActive
  let resultValue = if active then
                      case rest of
                        [] -> snd t1
                        _  -> calcRem (snd t1 : map snd rest)
                    else Unit
  return (fst t1 ++ tokensRest, resultValue)

termExponential :: ParsecT [Token] ProgramState IO ([Token], Value)
termExponential = do
  t1 <- termEnd
  rest <- many (do
                  op <- exponentialToken
                  t2 <- termEnd
                  return (op : fst t2, snd t2))
  let tokensRest = concatMap fst rest
  active <- checkActive
  let resultValue = if active then
                      case rest of
                        [] -> snd t1
                        _  -> calcExp (snd t1 : map snd rest)
                    else Unit
  return (fst t1 ++ tokensRest, resultValue)

termEnd :: ParsecT [Token] ProgramState IO ([Token], Value)
termEnd = (try increment)
        <|>
        (try decrement)
        <|>
        (try functionCall)
        <|>
        (try containerAccess)
        <|>
        (do
            idTok <- idToken
            active <- checkActive
            if active then do
                s <- getState
                let Token _ (Id varName) = idTok
                let (_, _, v) = var_search varName s
                return ([idTok], v)
            else return ([idTok], Unit)
        )
        <|>
        (try (do
            lp <- leftParentesisToken
            exp1 <- expression
            rp <- rightParentesisToken
            return (lp : fst exp1 ++ [rp], snd exp1))
        )
        <|>
        literalExp
        <|>
        (do
            op <- minusToken
            exp1 <- termEnd
            active <- checkActive
            let val = if active then
                        case snd exp1 of
                          VInt i   -> VInt (-i)
                          VFloat f -> VFloat (-f)
                          _        -> Unit
                      else Unit
            return (op : fst exp1, val)
        )
        <|>
        (do
            _ <- refToken
            fail "Operador de referencia '&' nao pode ser avaliado como expressao (R-value)")

literalExp :: ParsecT [Token] ProgramState IO ([Token], Value)
literalExp =
              (do
                it <- intToken
                let Token _ (Int v) = it
                return ([it], VInt v))
              <|>
              (do
                ct <- charToken
                let Token _ (Char c) = ct
                return ([ct], VChar c))
              <|>
              (do
                bt <- boolToken
                let Token _ (Bool b) = bt
                return ([bt], VBool b))
              <|>
              (do
                ft <- floatToken
                let Token _ (Float f) = ft
                return ([ft], VFloat f))
              <|>
              (do
                st <- stringToken
                let Token _ (String s) = st
                return ([st], VString s))
              <|>
              listLiteral

listLiteral :: ParsecT [Token] ProgramState IO ([Token], Value)
listLiteral = do
                lb <- leftBracketToken
                (elemTokens, elemVals) <- listElements <|> return ([], [])
                rb <- rightBracketToken
                active <- checkActive
                let val = if active then VList elemVals else Unit
                return (lb : elemTokens ++ [rb], val)

listElements :: ParsecT [Token] ProgramState IO ([Token], [Value])
listElements = do
                 (toks1, v1) <- expression
                 rest <- many (do
                                 co <- commaToken
                                 (toksN, vN) <- expression
                                 return (co : toksN, vN))
                 return (toks1 ++ concatMap fst rest, v1 : map snd rest)

functionCall :: ParsecT [Token] ProgramState IO ([Token], Value)
functionCall = do
                  idTok <- idToken
                  (callTokens, args) <- paramsToCall
                  let Token _ (Id funcName) = idTok
                  active <- checkActive
                  if active then do
                      retVal <- invokeFunction funcName args
                      return (idTok : callTokens, retVal)
                  else
                      return (idTok : callTokens, Unit)

paramsToCall :: ParsecT [Token] ProgramState IO ([Token], [CallArg])
paramsToCall = do
                  lp <- leftParentesisToken
                  (argTokens, args) <- callArgs <|> return ([], [])
                  rp <- rightParentesisToken
                  return (lp : argTokens ++ [rp], args)

callArgs :: ParsecT [Token] ProgramState IO ([Token], [CallArg])
callArgs = do
              (toks1, a1) <- singleCallArg
              rest <- many (do
                              co <- commaToken
                              (toksN, aN) <- singleCallArg
                              return (co : toksN, aN))
              return (toks1 ++ concatMap fst rest, a1 : map snd rest)

singleCallArg :: ParsecT [Token] ProgramState IO ([Token], CallArg)
singleCallArg = (try (do
                   rt <- refToken
                   idTok <- idToken
                   notFollowedBy (leftBracketToken
                                  <|> leftParentesisToken
                                  <|> plusToken
                                  <|> minusToken
                                  <|> timesToken
                                  <|> divideToken
                                  <|> remainderToken
                                  <|> exponentialToken)
                   let Token _ (Id varName) = idTok
                   return ([rt, idTok], ArgRef [rt, idTok] varName)))
                <|>
                (do
                   _ <- refToken
                   fail "Parametro por referencia exige uma variavel (L-value); expressao (R-value) nao possui endereco na pilha")
                <|>
                (do
                   expRes <- expression
                   return (fst expRes, ArgExpr expRes))

resolveCallBindings :: [Param] -> [CallArg] -> VarTable -> [VarEntry]
resolveCallBindings [] [] _ = []
resolveCallBindings (Param ByVal pName : ps) (ArgExpr (_, val) : as) callerVt =
    (pName, getType val, val) : resolveCallBindings ps as callerVt
resolveCallBindings (Param ByVal pName : _) (ArgRef _ varName : _) _ =
    error ("Argumento por referencia '&" ++ varName ++ "' passado para parametro por valor '" ++ pName ++ "'")
resolveCallBindings (Param ByRef pName : ps) (ArgRef _ varName : as) callerVt =
    let (targetKey, targetType) = resolveVarKey varName callerVt
    in (pName, targetType, VRef targetKey) : resolveCallBindings ps as callerVt
resolveCallBindings (Param ByRef pName : ps) (ArgExpr ([Token _ (Id varName)], _) : as) callerVt =
    let (targetKey, targetType) = resolveVarKey varName callerVt
    in (pName, targetType, VRef targetKey) : resolveCallBindings ps as callerVt
resolveCallBindings (Param ByRef pName : _) (ArgExpr _ : _) _ =
    error ("Parametro por referencia '" ++ pName ++ "' exige uma variavel (L-value) como argumento")
resolveCallBindings _ _ _ =
    error "Numero incorreto de argumentos na chamada de subprograma"

invokeFunction :: String -> [CallArg] -> ParsecT [Token] ProgramState IO Value
invokeFunction funcName args = do
    s@(callerVt, _, callerActive) <- getState
    let (_, params, bodyTokens) = func_search funcName s
    if length params /= length args then
        fail ("Numero incorreto de argumentos na chamada de '" ++ funcName ++ "'")
    else do
        let bindings = resolveCallBindings params args callerVt
        updateState (pushFrame funcName)
        mapM_ (updateState . bindLocalEntry) bindings
        updateState (changeActive True)
        savedInput <- getInput
        setInput bodyTokens
        _ <- stmts
        eof
        setInput savedInput
        sAfter <- getState
        let retVal = fromMaybe Unit (getReturnVal sAfter)
        updateState popFrame
        updateState (changeActive callerActive)
        return retVal

containerAccess :: ParsecT [Token] ProgramState IO ([Token], Value)
containerAccess = do
                    idTok <- idToken
                    (accTokens, indices) <- access
                    active <- checkActive
                    if active then do
                        s <- getState
                        let Token _ (Id varName) = idTok
                        let (_, _, baseVal) = var_search varName s
                        case readIndexed baseVal indices of
                          Right val   -> return (idTok : accTokens, val)
                          Left errMsg -> fail errMsg
                    else
                        return (idTok : accTokens, Unit)

access :: ParsecT [Token] ProgramState IO ([Token], [Value])
access = do
          first <- singleIndex
          rest <- many singleIndex
          return (fst first ++ concatMap fst rest, snd first : map snd rest)
  where
    singleIndex = do
        lb <- leftBracketToken
        expRes <- expression
        rb <- rightBracketToken
        return (lb : fst expRes ++ [rb], snd expRes)

readIndexed :: Value -> [Value] -> Either String Value
readIndexed v [] = Right v
readIndexed (VList xs) (VInt i : rest)
    | i >= 0 && i < length xs = readIndexed (xs !! i) rest
    | otherwise               = Left ("Indice fora dos limites da lista: " ++ show i)
readIndexed (VString str) [VInt i]
    | i >= 0 && i < length str = Right (VChar (str !! i))
    | otherwise                = Left ("Indice fora dos limites da string: " ++ show i)
readIndexed _ _ = Left "Operacao de indexacao invalida para o tipo ou indice informado"

writeIndexed :: Value -> [Value] -> Value -> Either String Value
writeIndexed _ [] newVal = Right newVal
writeIndexed (VList xs) (VInt i : rest) newVal
    | i >= 0 && i < length xs = do
        updatedElem <- writeIndexed (xs !! i) rest newVal
        let (before, _:after) = splitAt i xs
        return (VList (before ++ updatedElem : after))
    | otherwise = Left ("Indice fora dos limites da lista: " ++ show i)
writeIndexed _ _ _ = Left "Atribuicao indexada requer uma lista e indices inteiros"

checkActive :: ParsecT [Token] ProgramState IO Bool
checkActive = do
                s <- getState
                return (getActive s)

parser :: [Token] -> IO (Either ParseError [Token])
parser = runParserT program initialState "Parsing error!"

main :: IO ()
main = do
    args <- getArgs
    let filePath = case args of
                     (p:_) -> p
                     []    -> "../examples/codigo.txt"
    tokens <- getTokens filePath
    result <- parser tokens
    case result of
      Left err -> print err
      Right _  -> return ()