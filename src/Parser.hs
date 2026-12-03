{- HLINT ignore "Redundant lambda" -}
module Main (main) where

import Scanner
import State
import Text.Parsec
import ParserToken
import Control.Monad.IO.Class (MonadIO(liftIO))
import System.Environment (getArgs)
import Data.Maybe (fromMaybe, isJust)

data CallArg = ArgExpr ([Token], Value)
             | ArgRef [Token] String

data Access = IndexAccess Value
            | FieldAccess String

program :: ParsecT [Token] ProgramState IO [Token]
program = do
            updateState (changeActive True)
            items <- many topLevelItem
            eof
            (_, funcTable, _, _) <- getState
            case lookupFunc "main" funcTable of
              Just _  -> do
                           _ <- invokeFunction "main" []
                           return ()
              Nothing -> return ()
            s <- getState
            liftIO (print s)
            return (concat items)

topLevelItem :: ParsecT [Token] ProgramState IO [Token]
topLevelItem = typeDecl <|> funcDecl <|> stmt

typeDecl :: ParsecT [Token] ProgramState IO [Token]
typeDecl = do
             dt <- defineTypeToken
             nameTok <- idToken
             let Token _ (Id typeName) = nameTok
             fields <- many1 (try typeField)
             s@(_, _, typeTable, _) <- getState
             let fieldDefs =
                     [ (fName,
                        if refTypeName == typeName
                          then OptionalType fType
                          else fType)
                     | (_, fName, fType, refTypeName) <- fields
                     ]
             if any (\(_, _, _, refTypeName) ->
                     refTypeName /= typeName && not (typeNameExists refTypeName typeTable)) fields
               then fail ("Tipo de campo ainda nao declarado na definicao de '" ++ typeName ++ "'")
               else case type_insert_checked (typeName, fieldDefs) s of
                      Right s' -> putState s'
                      Left err -> fail err
             return (dt : nameTok : concatMap (\(toks, _, _, _) -> toks) fields)

typeField :: ParsecT [Token] ProgramState IO ([Token], String, Type, String)
typeField = do
              fieldTok <- idToken
              col <- colonToken
              typeTok <- typeToken <|> idToken
              let Token _ (Id fieldName) = fieldTok
              let refTypeName = case typeTok of
                                  Token _ (Id tn)   -> tn
                                  Token _ (Type tn) -> tn
                                  _                 -> ""
              return ([fieldTok, col, typeTok], fieldName, typeFromName refTypeName, refTypeName)

funcDecl :: ParsecT [Token] ProgramState IO [Token]
funcDecl = do
              ft <- funcToken
              idTok <- idToken
              (paramTokens, params) <- funcParams

              let Token _ (Id funcName) = idTok
              activeBefore <- checkActive
              updateState (changeActive False)
              sts <- stmts
              s <- getState
              case func_insert_checked (funcName, params, sts) s of
                Right s' -> putState s'
                Left err -> fail err
              updateState (changeActive activeBefore)
              return (ft : idTok : paramTokens ++ sts)

funcParams :: ParsecT [Token] ProgramState IO ([Token], [Param])
funcParams = do
                p1 <- leftParentesisToken
                (paramTokens, params) <- paramList <|> return ([], [])
                p2 <- rightParentesisToken
                case findDuplicateParam params [] of
                  Just dupName -> fail ("Parametro '" ++ dupName ++ "' declarado em duplicidade")
                  Nothing      -> return (p1 : paramTokens ++ [p2], params)
  where
    findDuplicateParam [] _ = Nothing
    findDuplicateParam (Param _ name : rest) seen
        | name `elem` seen = Just name
        | otherwise        = findDuplicateParam rest (name : seen)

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
stmt = do
         isLvalueAssign <- option False (lookAhead (try (idToken >> (leftBracketToken <|> dotToken) >> return True)))
         if isLvalueAssign then lvalueAssignment
         else do
           isAssign <- option False (lookAhead (try (idList >> assignToken >> return True)))
           if isAssign then assignment
           else do
             isInc <- option False (lookAhead (try ((incrementToken >> idToken >> return True) <|> (idToken >> incrementToken >> return True))))
             if isInc then do
               inc <- increment
               return (fst inc)
             else do
               isDec <- option False (lookAhead (try ((decrementToken >> idToken >> return True) <|> (idToken >> decrementToken >> return True))))
               if isDec then do
                 dec <- decrement
                 return (fst dec)
               else
                 loop
                 <|> decision
                 <|> addStmt
                 <|> removeStmt
                 <|> (do
                       rt <- returnStmt
                       return (fst rt))
                 <|> (do
                       fc <- functionCall
                       return (fst fc))
                 <|> printp
                 <|> input
                 <|> status

assignment :: ParsecT [Token] ProgramState IO [Token]
assignment = do
          (idToks, names) <- idList
          as <- assignToken
          (expToks, values) <- expList

          if length names /= length values then
              fail "Quantidade de variaveis diferente da quantidade de valores na atribuicao"
          else do
              active <- checkActive
              if active then
                  mapM_ (\(varName, val) -> do
                           s <- getState
                           case assignVar varName val s of
                             Right s' -> putState s'
                             Left err -> fail err)
                        (zip names values)
              else return ()
              return (idToks ++ [as] ++ expToks)

lvalueAssignment :: ParsecT [Token] ProgramState IO [Token]
lvalueAssignment = do
          ida <- idToken
          (accTokens, path) <- accessChain
          as <- assignToken
          expRes <- expression

          active <- checkActive
          if active then do
              s@(_, _, typeTable, _) <- getState
              let Token _ (Id varName) = ida
              let (_, _, baseVal) = var_search varName s
              case writeAccess baseVal path (snd expRes) typeTable of
                Right updatedVal ->
                    case mutateExistingVar varName updatedVal s of
                      Right s' -> putState s'
                      Left err -> fail err
                Left errMsg -> fail errMsg
          else return ()
          return (ida : accTokens ++ as : fst expRes)

idList :: ParsecT [Token] ProgramState IO ([Token], [String])
idList = do
           first <- idToken
           rest <- many (do
                           co <- commaToken
                           i <- idToken
                           return (co, i))
           let toks  = first : concat [[co, i] | (co, i) <- rest]
           let names = [n | Token _ (Id n) <- first : map snd rest]
           return (toks, names)

expList :: ParsecT [Token] ProgramState IO ([Token], [Value])
expList = do
            (toks1, v1) <- expression
            rest <- many (do
                            co <- commaToken
                            (toksN, vN) <- expression
                            return (co : toksN, vN))
            return (toks1 ++ concatMap fst rest, v1 : map snd rest)

addStmt :: ParsecT [Token] ProgramState IO [Token]
addStmt = do
            (adTok, lp) <- try (do
                                  t <- idToken
                                  let Token _ (Id name) = t
                                  if name == "add" then do
                                      p <- leftParentesisToken
                                      return (t, p)
                                  else parserZero)
            targetTok <- idToken
            c <- commaToken
            expRes <- expression
            rp <- rightParentesisToken

            active <- checkActive
            if active then do
                s <- getState
                let Token _ (Id varName) = targetTok
                let (_, _, val) = var_search varName s
                case val of
                  VList items ->
                      case mutateExistingVar varName (VList (items ++ [snd expRes])) s of
                        Right s' -> putState s'
                        Left err -> fail err
                  other -> fail ("Operacao 'add' requer uma lista; recebido " ++ show (getType other))
            else return ()
            return (adTok : lp : targetTok : c : fst expRes ++ [rp])

removeStmt :: ParsecT [Token] ProgramState IO [Token]
removeStmt = do
               (rmTok, lp) <- try (do
                                     t <- idToken
                                     let Token _ (Id name) = t
                                     if name == "remove" then do
                                         p <- leftParentesisToken
                                         return (t, p)
                                     else parserZero)
               targetTok <- idToken
               c <- commaToken
               expRes <- expression
               rp <- rightParentesisToken

               active <- checkActive
               if active then do
                   s <- getState
                   let Token _ (Id varName) = targetTok
                   let (_, _, val) = var_search varName s
                   case (val, snd expRes) of
                     (VList items, VInt idx)
                         | idx < 0 || idx >= length items ->
                             fail ("Indice fora dos limites da lista: " ++ show idx)
                         | otherwise ->
                             let newList = take idx items ++ drop (idx + 1) items
                             in case mutateExistingVar varName (VList newList) s of
                                  Right s' -> putState s'
                                  Left err -> fail err
                     (VList _, otherIdx) ->
                         fail ("O indice de 'remove' deve ser inteiro; recebido " ++ show (getType otherIdx))
                     (otherVal, _) ->
                         fail ("Operacao 'remove' requer uma lista; recebido " ++ show (getType otherVal))
               else return ()
               return (rmTok : lp : targetTok : c : fst expRes ++ [rp])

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
                other -> fail ("Condicao do 'while' deve ser booleana; recebido " ++ show (getType other))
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
                other       -> fail ("Condicao do 'while' deve ser booleana; recebido " ++ show (getType other))

decision :: ParsecT [Token] ProgramState IO [Token]
decision = do
            ift <- ifToken
            expRes <- expression
            tt <- thenToken
            activeStart <- checkActive
            takenIf <- if activeStart then
                         case snd expRes of
                           VBool vb -> do
                                         updateState (changeActive vb)
                                         return vb
                           other    -> fail ("Condicao do 'if' deve ser booleana; recebido " ++ show (getType other))
                       else return False
            sts <- stmts
            (eif, takenAfterElif) <- parseElseIfs activeStart takenIf
            elseBranch <- (do
                             et <- elseToken
                             sBeforeElse <- getState
                             let hasReturned = isJust (getReturnVal sBeforeElse)
                             updateState (changeActive (activeStart && not takenAfterElif && not hasReturned))
                             stsElse <- stmts
                             return (et : stsElse))
                          <|> return []
            ei <- endIfToken
            sEnd <- getState
            if isJust (getReturnVal sEnd) then
                updateState (changeActive False)
            else
                updateState (changeActive activeStart)
            return (ift : fst expRes ++ tt : sts ++ eif ++ elseBranch ++ [ei])
  where
    parseElseIfs activeStart takenSoFar =
        (do
           eift <- elseIfToken
           sBefore <- getState
           let hasReturned = isJust (getReturnVal sBefore)
           let canTest = activeStart && not takenSoFar && not hasReturned
           updateState (changeActive canTest)
           expElif <- expression
           optThen <- optionMaybe thenToken
           matched <- if canTest then
                        case snd expElif of
                          VBool vb -> do
                                        updateState (changeActive vb)
                                        return vb
                          other    -> fail ("Condicao do 'elif' deve ser booleana; recebido " ++ show (getType other))
                      else return False
           stsElif <- stmts
           (restToks, finalTaken) <- parseElseIfs activeStart (takenSoFar || matched)
           let thenPart = maybe [] (:[]) optThen
           return (eift : fst expElif ++ thenPart ++ stsElif ++ restToks, finalTaken))
        <|> return ([], takenSoFar)

returnStmt :: ParsecT [Token] ProgramState IO ([Token], Value)
returnStmt = do
               rt <- returnToken
               expRes <- expression
               active <- checkActive
               if active then do
                   s <- getState
                   if currentFrameDepth s == 0 then
                       fail "Comando 'return' nao permitido fora de um subprograma"
                   else do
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
                    VInt a      -> liftIO (Prelude.print a)
                    VFloat a    -> liftIO (Prelude.print a)
                    VChar a     -> liftIO (Prelude.print a)
                    VBool a     -> liftIO (Prelude.print a)
                    VString a   -> liftIO (Prelude.print a)
                    VNull       -> liftIO (Prelude.putStrLn "null")
                    VList a     -> liftIO (Prelude.print a)
                    recVal@(VRecord _ _) -> liftIO (Prelude.putStrLn (formatValue recVal))
                    VRef k      -> liftIO (Prelude.print k)
                    Unit        -> liftIO (Prelude.print ())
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
              rawStr <- liftIO getLine
              parsedVal <- case typeT of
                "int"    -> parseRead "int" rawStr VInt
                "float"  -> parseRead "float" rawStr VFloat
                "char"   -> parseChar rawStr
                "string" -> return (VString rawStr)
                "bool"   -> parseBool rawStr
                _        -> fail ("Tipo invalido em input: " ++ typeT)
              s <- getState
              case assignVar varName parsedVal s of
                Right s' -> putState s'
                Left err -> fail err
          else return ()
          return (inp : lp : idTok : c : ty : [rp])
  where
    parseRead tLabel str ctor =
        case reads str of
          [(val, "")] -> return (ctor val)
          _           -> fail ("Entrada invalida para o tipo " ++ tLabel ++ ": " ++ str)

    parseBool "true"  = return (VBool True)
    parseBool "false" = return (VBool False)
    parseBool "True"  = return (VBool True)
    parseBool "False" = return (VBool False)
    parseBool str     = fail ("Entrada invalida para o tipo bool: " ++ str)

    parseChar [c] = return (VChar c)
    parseChar str =
        case reads str of
          [(c, "")] -> return (VChar c)
          _         -> fail ("Entrada invalida para o tipo char: " ++ str)

status :: ParsecT [Token] ProgramState IO [Token]
status = do
           stTok <- statusToken
           active <- checkActive
           if active then do
               s <- getState
               liftIO (print s)
           else return ()
           return [stTok]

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
                VInt n ->
                    case assignVar varName (VInt (n + 1)) s of
                      Right s' -> putState s'
                      Left err -> fail err
                other -> fail ("Operador '++' requer variavel inteira; recebido " ++ show (getType other))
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
                VInt n ->
                    case assignVar varName (VInt (n - 1)) s of
                      Right s' -> putState s'
                      Left err -> fail err
                other -> fail ("Operador '--' requer variavel inteira; recebido " ++ show (getType other))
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
termLess = do
  t1 <- termLessEq
  mRest <- (do
              op <- lessToken
              t2 <- termLessEq
              active <- checkActive
              if active then
                case compareValues "<" (snd t1) (snd t2) of
                  Right ord -> return (Just (op : fst t2, VBool (ord == LT)))
                  Left err  -> fail err
              else return (Just (op : fst t2, Unit)))
           <|> return Nothing
  case mRest of
    Just (toks2, val) -> return (fst t1 ++ toks2, val)
    Nothing           -> return t1

termLessEq :: ParsecT [Token] ProgramState IO ([Token], Value)
termLessEq = do
  t1 <- termGreater
  mRest <- (do
              op <- lessEqToken
              t2 <- termGreater
              active <- checkActive
              if active then
                case compareValues "<=" (snd t1) (snd t2) of
                  Right ord -> return (Just (op : fst t2, VBool (ord /= GT)))
                  Left err  -> fail err
              else return (Just (op : fst t2, Unit)))
           <|> return Nothing
  case mRest of
    Just (toks2, val) -> return (fst t1 ++ toks2, val)
    Nothing           -> return t1

termGreater :: ParsecT [Token] ProgramState IO ([Token], Value)
termGreater = do
  t1 <- termGreaterEq
  mRest <- (do
              op <- greaterToken
              t2 <- termGreaterEq
              active <- checkActive
              if active then
                case compareValues ">" (snd t1) (snd t2) of
                  Right ord -> return (Just (op : fst t2, VBool (ord == GT)))
                  Left err  -> fail err
              else return (Just (op : fst t2, Unit)))
           <|> return Nothing
  case mRest of
    Just (toks2, val) -> return (fst t1 ++ toks2, val)
    Nothing           -> return t1

termGreaterEq :: ParsecT [Token] ProgramState IO ([Token], Value)
termGreaterEq = do
  t1 <- termEqual
  mRest <- (do
              op <- greaterEqToken
              t2 <- termEqual
              active <- checkActive
              if active then
                case compareValues ">=" (snd t1) (snd t2) of
                  Right ord -> return (Just (op : fst t2, VBool (ord /= LT)))
                  Left err  -> fail err
              else return (Just (op : fst t2, Unit)))
           <|> return Nothing
  case mRest of
    Just (toks2, val) -> return (fst t1 ++ toks2, val)
    Nothing           -> return t1

termEqual :: ParsecT [Token] ProgramState IO ([Token], Value)
termEqual = do
  t1 <- termPlus
  mRest <- (do
              op <- equalToken
              t2 <- termPlus
              active <- checkActive
              if active then
                case equalValues (snd t1) (snd t2) of
                  Right eq -> return (Just (op : fst t2, VBool eq))
                  Left err -> fail err
              else return (Just (op : fst t2, Unit)))
           <|> return Nothing
  case mRest of
    Just (toks2, val) -> return (fst t1 ++ toks2, val)
    Nothing           -> return t1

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
termEnd = do
            isCast <- option False (lookAhead (try (typeToken >> leftParentesisToken >> return True)))
            if isCast then typeCast
            else do
              isInc <- option False (lookAhead (try ((incrementToken >> idToken >> return True) <|> (idToken >> incrementToken >> return True))))
              if isInc then increment
              else do
                isDec <- option False (lookAhead (try ((decrementToken >> idToken >> return True) <|> (idToken >> decrementToken >> return True))))
                if isDec then decrement
                else do
                  isSize <- option False (lookAhead (try (do
                                                             t <- idToken
                                                             let Token _ (Id n) = t
                                                             if n == "size" then leftParentesisToken >> return True else parserZero)))
                  if isSize then sizeExp
                  else do
                    mCallName <- optionMaybe (lookAhead (try (do
                                                                t <- idToken
                                                                _ <- leftParentesisToken
                                                                let Token _ (Id n) = t
                                                                return n)))
                    case mCallName of
                      Just targetName -> do
                          (_, _, typeTable, _) <- getState
                          if typeNameExists targetName typeTable then
                              recordConstructor
                          else
                              functionCall
                      Nothing -> do
                        isAccess <- option False (lookAhead (try (idToken >> (leftBracketToken <|> dotToken) >> return True)))
                        if isAccess then containerAccess
                        else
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
                          (do
                              lp <- leftParentesisToken
                              exp1 <- expression
                              rp <- rightParentesisToken
                              return (lp : fst exp1 ++ [rp], snd exp1)
                          )
                          <|>
                          literalExp
                          <|>
                          (do
                              op <- minusToken
                              exp1 <- termEnd
                              active <- checkActive
                              if active then
                                case snd exp1 of
                                  VInt i   -> return (op : fst exp1, VInt (-i))
                                  VFloat f -> return (op : fst exp1, VFloat (-f))
                                  other    -> fail ("Operador unario '-' invalido para o tipo " ++ show (getType other))
                              else return (op : fst exp1, Unit)
                          )
                          <|>
                          (do
                              _ <- refToken
                              fail "Operador de referencia '&' nao pode ser avaliado como expressao (R-value)"
                          )

sizeExp :: ParsecT [Token] ProgramState IO ([Token], Value)
sizeExp = do
            idTok <- idToken
            lp <- leftParentesisToken
            expRes <- expression
            rp <- rightParentesisToken
            active <- checkActive
            let toks = idTok : lp : fst expRes ++ [rp]
            if active then
                case snd expRes of
                  VList items -> return (toks, VInt (length items))
                  VString str -> return (toks, VInt (length str))
                  other       -> fail ("Operacao 'size' requer lista ou string; recebido " ++ show (getType other))
            else
                return (toks, Unit)

recordConstructor :: ParsecT [Token] ProgramState IO ([Token], Value)
recordConstructor = do
    typeTokenId <- idToken
    let Token _ (Id typeName) = typeTokenId
    lp <- leftParentesisToken
    fields <- constructorFields
    rp <- rightParentesisToken
    active <- checkActive
    value <- if not active
        then return Unit
        else do
            (_, _, typeTable, _) <- getState
            case record_create typeName
                    [(name, fieldValue) | (_, name, fieldValue) <- fields]
                    typeTable of
                Left message -> fail message
                Right result -> return result
    let fieldTokens = concatMap (\(tokens, _, _) -> tokens) fields
    return (typeTokenId : lp : fieldTokens ++ [rp], value)

constructorFields :: ParsecT [Token] ProgramState IO [([Token], String, Value)]
constructorFields = do
    first <- optionMaybe constructorField
    case first of
        Nothing -> return []
        Just field -> do
            rest <- many (do
                comma <- commaToken
                next <- constructorField
                return (comma, next))
            return (field : [ (comma : tokens, name, value)
                            | (comma, (tokens, name, value)) <- rest ])

constructorField :: ParsecT [Token] ProgramState IO ([Token], String, Value)
constructorField = do
    nameToken <- idToken
    assign <- assignToken
    value <- expression
    let Token _ (Id name) = nameToken
    return (nameToken : assign : fst value, name, snd value)

typeCast :: ParsecT [Token] ProgramState IO ([Token], Value)
typeCast = do
             tt <- typeToken
             lp <- leftParentesisToken
             expRes <- expression
             rp <- rightParentesisToken
             active <- checkActive
             if active then do
                 let Token _ (Type targetName) = tt
                 case applyCast targetName (snd expRes) of
                   Right v  -> return (tt : lp : fst expRes ++ [rp], v)
                   Left err -> fail err
             else
                 return (tt : lp : fst expRes ++ [rp], Unit)
  where
    applyCast "float" (VInt i)    = Right (VFloat (fromIntegral i))
    applyCast "float" (VFloat f)  = Right (VFloat f)
    applyCast "float" (VString s) =
        case reads s of
          [(f, "")] -> Right (VFloat f)
          _         -> Left ("Coercao invalida de string '" ++ s ++ "' para float")
    applyCast "int" (VInt i)      = Right (VInt i)
    applyCast "int" (VFloat f)    = Right (VInt (truncate f))
    applyCast "int" (VChar c)     = Right (VInt (fromEnum c))
    applyCast "int" (VString s)   =
        case reads s of
          [(i, "")] -> Right (VInt i)
          _         -> Left ("Coercao invalida de string '" ++ s ++ "' para int")
    applyCast "string" (VString s) = Right (VString s)
    applyCast "string" (VInt i)    = Right (VString (show i))
    applyCast "string" (VFloat f)  = Right (VString (show f))
    applyCast "string" (VBool b)   = Right (VString (if b then "true" else "false"))
    applyCast "string" (VChar c)   = Right (VString [c])
    applyCast "bool" (VBool b)     = Right (VBool b)
    applyCast "bool" (VInt i)      = Right (VBool (i /= 0))
    applyCast "char" (VChar c)     = Right (VChar c)
    applyCast "char" (VInt i)      = Right (VChar (toEnum i))
    applyCast target v             =
        Left ("Coercao invalida para " ++ target ++ " a partir de " ++ show (getType v))

literalExp :: ParsecT [Token] ProgramState IO ([Token], Value)
literalExp =
              (do
                nt <- nullToken
                return ([nt], VNull))
              <|>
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
                                  <|> dotToken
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

resolveCallBindings :: [Param] -> [CallArg] -> VarTable -> Either String [VarEntry]
resolveCallBindings [] [] _ = Right []
resolveCallBindings (Param ByVal pName : ps) (ArgExpr (_, val) : as) callerVt = do
    rest <- resolveCallBindings ps as callerVt
    Right ((pName, getType val, val) : rest)
resolveCallBindings (Param ByVal pName : _) (ArgRef _ varName : _) _ =
    Left ("Argumento por referencia '&" ++ varName ++ "' passado para parametro por valor '" ++ pName ++ "'")
resolveCallBindings (Param ByRef pName : ps) (ArgRef _ varName : as) callerVt = do
    (targetKey, targetType) <- resolveVarKey varName callerVt
    rest <- resolveCallBindings ps as callerVt
    Right ((pName, targetType, VRef targetKey) : rest)
resolveCallBindings (Param ByRef pName : ps) (ArgExpr ([Token _ (Id varName)], _) : as) callerVt = do
    (targetKey, targetType) <- resolveVarKey varName callerVt
    rest <- resolveCallBindings ps as callerVt
    Right ((pName, targetType, VRef targetKey) : rest)
resolveCallBindings (Param ByRef pName : _) (ArgExpr _ : _) _ =
    Left ("Parametro por referencia '" ++ pName ++ "' exige uma variavel (L-value) como argumento")
resolveCallBindings _ _ _ =
    Left "Numero incorreto de argumentos na chamada de subprograma"

invokeFunction :: String -> [CallArg] -> ParsecT [Token] ProgramState IO Value
invokeFunction funcName args = do
    s@(callerVt, _, _, callerActive) <- getState
    let (_, params, bodyTokens) = func_search funcName s
    if length params /= length args then
        fail ("Numero incorreto de argumentos na chamada de '" ++ funcName ++ "'")
    else
        case resolveCallBindings params args callerVt of
          Left errMsg -> fail errMsg
          Right bindings -> do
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
                    (accTokens, path) <- accessChain
                    active <- checkActive
                    if active then do
                        s <- getState
                        let Token _ (Id varName) = idTok
                        let (_, _, baseVal) = var_search varName s
                        case readAccess baseVal path of
                          Right val   -> return (idTok : accTokens, val)
                          Left errMsg -> fail errMsg
                    else
                        return (idTok : accTokens, Unit)

accessChain :: ParsecT [Token] ProgramState IO ([Token], [Access])
accessChain = do
                first <- singleAccess
                rest <- many singleAccess
                return (fst first ++ concatMap fst rest, snd first : map snd rest)
  where
    singleAccess =
        (do
           lb <- leftBracketToken
           expRes <- expression
           rb <- rightBracketToken
           return (lb : fst expRes ++ [rb], IndexAccess (snd expRes)))
        <|>
        (do
           dot <- dotToken
           fieldTok <- idToken
           let Token _ (Id fName) = fieldTok
           return ([dot, fieldTok], FieldAccess fName))

readAccess :: Value -> [Access] -> Either String Value
readAccess v [] = Right v
readAccess (VList xs) (IndexAccess (VInt i) : rest)
    | i >= 0 && i < length xs = readAccess (xs !! i) rest
    | otherwise               = Left ("Indice fora dos limites da lista: " ++ show i)
readAccess (VString str) [IndexAccess (VInt i)]
    | i >= 0 && i < length str = Right (VChar (str !! i))
    | otherwise                = Left ("Indice fora dos limites da string: " ++ show i)
readAccess recVal@(VRecord _ _) (FieldAccess fieldName : rest) = do
    nextVal <- record_get recVal fieldName
    readAccess nextVal rest
readAccess VNull (FieldAccess fieldName : _) =
    Left ("Tentativa de acessar o campo '" ++ fieldName ++ "' em um valor null")
readAccess _ (IndexAccess _ : _) =
    Left "Operacao de indexacao invalida para o tipo ou indice informado"
readAccess other (FieldAccess _ : _) =
    Left ("Acesso por ponto exige um registro; recebido " ++ show (getType other))

writeAccess :: Value -> [Access] -> Value -> TypeTable -> Either String Value
writeAccess _ [] newVal _ = Right newVal
writeAccess (VList xs) (IndexAccess (VInt i) : rest) newVal tt
    | i >= 0 && i < length xs = do
        updatedElem <- writeAccess (xs !! i) rest newVal tt
        case splitAt i xs of
          (before, _:after) -> Right (VList (before ++ updatedElem : after))
          _                 -> Left ("Indice fora dos limites da lista: " ++ show i)
    | otherwise = Left ("Indice fora dos limites da lista: " ++ show i)
writeAccess (VList _) (IndexAccess _ : _) _ _ =
    Left "O indice da lista deve ser um inteiro"
writeAccess recVal@(VRecord _ _) (FieldAccess fieldName : rest) newVal tt = do
    currentFieldVal <- record_get recVal fieldName
    updatedFieldVal <- writeAccess currentFieldVal rest newVal tt
    record_update_checked recVal fieldName updatedFieldVal tt
writeAccess _ (IndexAccess _ : _) _ _ =
    Left "Atribuicao indexada requer uma lista"
writeAccess other (FieldAccess _ : _) _ _ =
    Left ("Atribuicao de campo exige um registro; recebido " ++ show (getType other))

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
                     []    -> "testbench.txt"
    tokens <- getTokens filePath
    result <- parser tokens
    case result of
      Left err -> print err
      Right _  -> return ()