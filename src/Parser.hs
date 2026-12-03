{- HLINT ignore "Redundant lambda" -}
module Main (main) where

import Scanner
import State
import Text.Parsec
import ParserToken
import Layout
import System.Environment (getArgs)
import Control.Monad.IO.Class (MonadIO(liftIO))
import Text.Parsec (updateState)

data Access = IndexAccess Value | FieldAccess String

-- não terminais
program :: ParsecT [Token] ProgramState IO [Token]
program = do
            types <- typeDecls <|> return []
            fs <- funcDecls
            s<-getState
            eof
            return (types ++ fs)

funcDecls :: ParsecT [Token] ProgramState IO [Token]
funcDecls = do
               f <- funcDecl
               fs <- funcDecls <|> return []
               return (f ++ fs)

typeDecls :: ParsecT [Token] ProgramState IO [Token]
typeDecls = do
              td <- try typeDecl
              rest <- typeDecls <|> return []
              return (td ++ rest)

typeDecl :: ParsecT [Token] ProgramState IO [Token]
typeDecl = do
    keyword <- defineTypeToken
    nameToken <- idToken
    let Token _ (Id name) = nameToken
    indent <- indentToken <?> "campos indentados do tipo"
    fields <- many1 typeField
    dedent <- dedentToken
    state <- getState
    let (_, _, _, _, _, table) = state
    let fieldTypes =
            [ (fieldName,
                if referencedType == name
                    then OptionalType fieldType
                    else fieldType)
            | (_, fieldName, fieldType, referencedType) <- fields
            ]
    if any (\(_, _, _, typeName) ->
            typeName /= name && not (typeNameExists typeName table)) fields
        then fail "tipo de campo ainda nao declarado"
        else case type_insert (name, fieldTypes) table of
            Left message -> fail message
            Right newTable -> updateState (\(vt, ft, exs, active, ident, _) ->
                (vt, ft, exs, active, ident, newTable))
    return (keyword : nameToken : indent : concatMap (\(tokens, _, _, _) -> tokens) fields ++ [dedent])

typeField :: ParsecT [Token] ProgramState IO ([Token], String, Type, String)
typeField = do
    fieldToken <- idToken
    colon <- colonToken
    fieldType <- typeToken <|> idToken
    let Token _ (Id fieldName) = fieldToken
    let typeName = case fieldType of
            Token _ (Id name) -> name
            Token _ (Type name) -> name
            _ -> ""
    let declaredType = typeFromName typeName
    return ([fieldToken, colon, fieldType], fieldName, declaredType, typeName)

funcDecl :: ParsecT [Token] ProgramState IO [Token]
funcDecl = do
              ft <- funcToken
              id <- idToken
              let Token _ (Id funcName) = id
              if funcName == "main" then updateState (changeActive True) else return ()
              pa <- funcParams

              sts <- block
              updateState(function_insert (funcName,snd pa,tail sts))
              
              return (ft:id:(fst pa) ++ sts)

funcParams :: ParsecT [Token] ProgramState IO ([Token],[String])
funcParams = do
                p1 <- leftParentesisToken
                ids <- idList <|> return ([],[])
                p2 <- rightParentesisToken
                return ((p1:(fst ids) ++ [p2]),(snd ids))

block :: ParsecT [Token] ProgramState IO [Token]
block = do
          i <- indentToken <?> "um bloco indentado"
          updateState(incrementIdent)
          sts <- stmts
          active <- checkActive
          if active then
                do
                  s <- getState
                  let (vart,funct,exes,act,i,tt) = s
                  iden <- getIdent
                  exesIdTop <- getExecutionStackTop
                  updateState(changeState ((filter (\(_,_,_,i,s) -> not (i == iden && s == exesIdTop)) vart),funct,exes,act,i,tt))
          else return ()
          updateState(decrementIdent)
          hasReturn <- hasExecutionStackTopReturnValue
          if not hasReturn then
                                do
                                  d <- dedentToken
                                  return (i : sts ++ [d])
          else return (i : sts)

stmts :: ParsecT [Token] ProgramState IO [Token]
stmts =  do
            st <- stmt
            rest <- stmts <|> return []
            return (st++rest)

stmt :: ParsecT [Token] ProgramState IO [Token]
stmt = listAssignment
        <|> (try assignment)
        <|> loop
        <|> decision
        <|> add
        <|> remove
        <|> (do
              rt<-returnStmt
              return(fst rt))
        <|> (try (do
                    inc <- increment
                    return(fst inc) ))
        <|> (try (do
                    dec <- decrement
                    return(fst dec)))
        <|> (try (do
                    fc <- functionCall
                    return(fst fc)))
        <|> printp
        <|> input
        <|> status

--assignment :: ParsecT [Token] ProgramState IO [Token]
--assignment = do
  --        ids <- iDs
    --      as <- assignToken
      --    exps <- expressions
        --  return (ids ++ [as] ++ exps)

assignment :: ParsecT [Token] ProgramState IO [Token]
assignment = do
          (idToks, names) <- idList
          as <- assignToken
          (expToks, values) <- expList

          if length names /= length values
            then fail "quantidade de variaveis diferente da quantidade de valores"
            else return ()

          active <- checkActive
          if active
            then 
                do 
                    iden <- getIdent
                    execTopId <- getExecutionStackTop
                    mapM_ (\(n, v) -> updateState (variable_insert (n, getType v, v,iden, execTopId)))
                       (zip names values)
            else return ()

          return (idToks ++ [as] ++ expToks)

listAssignment :: ParsecT [Token] ProgramState IO [Token]
listAssignment = do
    id <- try (do
        i <- idToken
        lookAhead (leftBracketToken <|> dotToken)
        return i)
    acc <- many1 access
    as <- assignToken
    exp <- expression
    active <- checkActive

    if active then do
        s <- getState
        execTopId <- getExecutionStackTop

        let Token _ (Id varName) = id
        let (_,_,v,iden,_) = var_search varName execTopId s
        let path = map snd acc
        let (_, _, _, _, _, typeTable) = s

        case accessUpdate v path (snd exp) typeTable of
            Right newValue ->
                updateState (variable_update
                    (varName, getType newValue, newValue, iden, execTopId))

            Left msg -> fail msg
    else return ()
    return (id : concatMap fst acc ++ [as] ++ fst exp)

-- um id, depois zero ou mais (virgula id). Devolve os tokens e os nomes
idList :: ParsecT [Token] ProgramState IO ([Token],[String])
idList = do
          first <- idToken
          rest <- many (do
                          co <- commaToken
                          i <- idToken
                          return (co, i))
          let toks = first : concat [[co, i] | (co, i) <- rest]
          let names = [n | Token _ (Id n) <- first : map snd rest]
          return (toks, names)

-- uma expressao, depois zero ou mais (virgula expressao). Devolve os tokens e os valores
expList :: ParsecT [Token] ProgramState IO ([Token],[Value])
expList = do
            e1 <- expression
            rest <- many (do
                            co <- commaToken
                            e <- expression
                            return (co : fst e, snd e))
            return (fst e1 ++ concatMap fst rest, snd e1 : map snd rest)

loop :: ParsecT [Token] ProgramState IO [Token]
loop = do
          pc <- getInput
          wt <- whileToken
          exp <- expression
          dt <- doToken
          
          active <- checkActive
          if active then
                        do
                          let v = case snd exp of
                                    VBool b -> b 
                                    _ -> error "A expressão do bloco while deve ser booleana"
                          updateState(changeActive v)
                          sts <- block
                          if v then 
                                    do
                                      setInput(pc)
                                      return (wt: (fst exp) ++ dt:sts)
                          else
                              do
                                updateState(changeActive active)
                                return (wt: (fst exp) ++ dt:sts)
          else  
              do
                sts <- block
                return (wt: (fst exp) ++ dt:sts)


decision :: ParsecT [Token] ProgramState IO [Token]
decision =do
            ift <- ifToken
            exp <- expression
            tt <- thenToken
            activeStart <- checkActive
            if activeStart then 
                                do 
                                  case snd exp of
                                    VBool vb -> updateState(changeActive vb)
            else return ()
            sts <- block
            elsePart <- (do
                            eif<- many (do
                                          eift <- elseIfToken
                                          active <- checkActive
                                          let ok = activeStart && not active
                                          updateState(changeActive ok) 
                                          exp <- expression
                                          if ok then 
                                            do 
                                              case snd exp of
                                                VBool vb -> updateState(changeActive vb)
                                          else return ()
                                          sts <-block
                                          active2 <- checkActive
                                          if active2 then return ()
                                          else updateState(changeActive active)
                                          return(eift:(fst exp) ++ sts))
                            et <- elseToken
                            active <- checkActive
                            updateState(changeActive (activeStart && not active)) 
                            sts <- block
                            return (concat eif ++ et:sts))
                        <|> return []
            
            updateState(changeActive activeStart)
            return (ift: (fst exp) ++ tt:sts ++ elsePart)


returnStmt :: ParsecT [Token] ProgramState IO ([Token],Value)
returnStmt = do
               rt <- returnToken
               exp <- expression
               active <- checkActive
               if active then 
                              do
                                updateState(executionStack_atributte_return_value (snd exp))
                                returnPoint <- getExecutionStackTopTokens
                                setInput ((Token (AlexPn 0 0 0) EndFuncExe):returnPoint)
                else return ()
               return(rt:(fst exp),snd exp)

printp :: ParsecT [Token] ProgramState IO [Token]
printp = do
            pt<- printToken
            exp <- expression
            active <- checkActive
            if active then (do
                              let (_,v) = exp
                              case v of
                                  VInt a -> liftIO (Prelude.print a)
                                  VFloat a -> liftIO (Prelude.print a)
                                  VChar a -> liftIO (Prelude.print a)
                                  VBool a -> liftIO (Prelude.print a)
                                  VString a -> liftIO (Prelude.print a)
                                  VNull -> liftIO (Prelude.putStrLn "null")
                                  VList a -> liftIO (Prelude.print a))
            else return ()
            return (pt:(fst exp))

input :: ParsecT [Token] ProgramState IO [Token]
input = do
          inp <- inputToken
          lp <- leftParentesisToken
          id <- idToken
          c <- commaToken
          ty <- typeToken
          rp <- rightParentesisToken

          active <- checkActive
          if active then
            let Token _ (Type typeT) = ty
                Token _ (Id varName) = id in
            do
              v <- liftIO(getLine)
              iden <- getIdent
              execTopId <- getExecutionStackTop
              case typeT of
                "int" -> updateState (variable_update (varName,IntType,VInt (read v),iden,execTopId))
                "float" -> updateState (variable_update (varName,FloatType,VFloat (read v),iden,execTopId))
                "char" -> updateState (variable_update (varName,CharType,VChar (read v),iden,execTopId))
                "string" -> updateState (variable_update (varName,StringType,VString v,iden,execTopId))
                "bool" -> updateState (variable_update (varName,BoolType,VBool (read v),iden,execTopId))
          else return ()
          return (inp:lp:id:c:ty:[rp])
-- add(lista, elemento)
add :: ParsecT [Token] ProgramState IO [Token]
add = do
    (ad, lp) <- try (do
        t <- idToken
        let Token _ (Id name) = t
        if name == "add" then do
            p <- leftParentesisToken
            return (t, p)
        else parserZero)

    id <- idToken
    c <- commaToken
    exp <- expression
    rp <- rightParentesisToken

    active <- checkActive

    if active then do
        s <- getState
        execTopId <- getExecutionStackTop

        let Token _ (Id varName) = id
        let (_,_,v,iden,_) = var_search varName execTopId s

        case v of
            VList values ->
                updateState (variable_update
                    (varName, ListType, VList (values ++ [snd exp]),
                     iden, execTopId))

            _ -> fail "A variavel deve ser uma lista"

    else return ()

    return (ad : lp : id : c : fst exp ++ [rp])
-- remove(lista, elemento)
remove :: ParsecT [Token] ProgramState IO [Token]
remove = do
    pos <- getPosition
    (rm, lp) <- try (do
        t <- idToken
        let Token _ (Id name) = t
        if name == "remove" then do
            p <- leftParentesisToken
            return (t, p)
        else parserZero)

    id <- idToken
    c <- commaToken
    exp <- expression
    rp <- rightParentesisToken

    active <- checkActive

    if active then do
        s <- getState
        execTopId <- getExecutionStackTop

        let Token _ (Id varName) = id
        let (_,_,v,iden,_) = var_search varName execTopId s

        case (v, snd exp) of
            (VList values, VInt i) ->
                if i < 0 || i >= length values then do
                    setPosition pos
                    fail "Indice fora dos limites da lista"
                else do
                    let newList = take i values ++ drop (i + 1) values

                    updateState (variable_update
                        (varName, ListType, VList newList,
                         iden, execTopId))

            (VList _, _) ->
                fail "O indice deve ser um inteiro"

            _ -> fail "A variavel deve ser uma lista"

    else return ()

    return (rm : lp : id : c : fst exp ++ [rp])

increment :: ParsecT [Token] ProgramState IO ([Token],Value)
increment = (do
               it <- incrementToken
               idt <- idToken
               return((it:[idt]),Unit))
            <|>
            (do
               idt <- idToken
               it <- incrementToken
               return((idt:[it]),Unit))

decrement :: ParsecT [Token] ProgramState IO ([Token],Value)
decrement = (do
               dt <- decrementToken
               id <- idToken
               return((dt:[id]),Unit))
            <|>
            (do
               id <- idToken
               dt <- decrementToken
               return((id:[dt]),Unit))

expression :: ParsecT [Token] ProgramState IO ([Token],Value)
expression = do
  t1 <- termAnd
  rest <- many (do
                  op <- orToken
                  t2 <- termAnd
                  return ((op : (fst t2)), snd t2))
  let tokensRest= concat (fmap fst rest)
  active <- checkActive
  let result_value = if active then
                      case rest of
                        [] -> snd t1
                        _ -> calcOr ((snd t1):(fmap snd rest))
                     else Unit

  return (((fst t1) ++ tokensRest),result_value)

termAnd :: ParsecT [Token] ProgramState IO ([Token],Value)
termAnd = do
  t1 <- termLess
  rest <- many (do
                  op <- andToken
                  t2 <- termLess
                  return ((op: (fst t2)),snd t2))
  let tokensRest= concat (fmap fst rest)

  active <- checkActive
  let result_value =if active then
                     case rest of
                      [] -> snd t1
                      _ -> calcAnd ((snd t1):(fmap snd rest))
                    else  Unit

  return (((fst t1) ++ tokensRest),result_value)

termLess :: ParsecT [Token] ProgramState IO ([Token], Value)
termLess = do
  t1 <- termLessEq
  mOp <- optionMaybe (try (do
            op <- lessToken
            t2 <- termLessEq
            return (op, t2)))
  case mOp of
    Nothing -> return t1
    Just (op, t2) -> do
      active <- checkActive
      let result_value = if active then VBool (snd t1 < snd t2) else Unit
      return (fst t1 ++ [op] ++ fst t2, result_value)

termLessEq :: ParsecT [Token] ProgramState IO ([Token], Value)
termLessEq = do
  t1 <- termGreater
  mOp <- optionMaybe (try (do
            op <- lessEqToken
            t2 <- termGreater
            return (op, t2)))
  case mOp of
    Nothing -> return t1
    Just (op, t2) -> do
      active <- checkActive
      let result_value = if active then VBool (snd t1 <= snd t2) else Unit
      return (fst t1 ++ [op] ++ fst t2, result_value)

termGreater :: ParsecT [Token] ProgramState IO ([Token], Value)
termGreater = do
  t1 <- termGreaterEq
  mOp <- optionMaybe (try (do
            op <- greaterToken
            t2 <- termGreaterEq
            return (op, t2)))
  case mOp of
    Nothing -> return t1
    Just (op, t2) -> do
      active <- checkActive
      let result_value = if active then VBool (snd t1 > snd t2) else Unit
      return (fst t1 ++ [op] ++ fst t2, result_value)

termGreaterEq :: ParsecT [Token] ProgramState IO ([Token], Value)
termGreaterEq = do
  t1 <- termEqual
  mOp <- optionMaybe (try (do
            op <- greaterEqToken
            t2 <- termEqual
            return (op, t2)))
  case mOp of
    Nothing -> return t1
    Just (op, t2) -> do
      active <- checkActive
      let result_value = if active then VBool (snd t1 >= snd t2) else Unit
      return (fst t1 ++ [op] ++ fst t2, result_value)

termEqual :: ParsecT [Token] ProgramState IO ([Token], Value)
termEqual = do
  t1 <- termPlus
  mOp <- optionMaybe (try (do
            op <- equalToken
            t2 <- termPlus
            return (op, t2)))
  case mOp of
    Nothing -> return t1
    Just (op, t2) -> do
      active <- checkActive
      let result_value = if active then VBool (snd t1 == snd t2) else Unit
      return (fst t1 ++ [op] ++ fst t2, result_value)

termPlus :: ParsecT [Token] ProgramState IO ([Token],Value)
termPlus = do
  t1 <- termMinus
  rest <- many (do
                  op <- plusToken
                  t2 <- termMinus
                  return ((op: (fst t2)),snd t2))
  let tokensRest= concat (fmap fst rest)

  active <- checkActive
  let result_value =  if active then
                        case rest of
                          [] -> snd t1
                          _ -> calcSum ((snd t1):(fmap snd rest))
                      else Unit

  return (((fst t1) ++ tokensRest),result_value)

termMinus :: ParsecT [Token] ProgramState IO ([Token],Value)
termMinus = do
  t1 <- termTimes
  rest <- many (do
                  op <- minusToken
                  t2 <- termTimes
                  return ((op: (fst t2)),snd t2))
  let tokensRest= concat (fmap fst rest)

  active <- checkActive
  let result_value = if active then
                      case rest of
                        [] -> snd t1
                        _ -> calcMinus ((snd t1):(fmap snd rest))
                     else Unit

  return (((fst t1) ++ tokensRest),result_value)

termTimes :: ParsecT [Token] ProgramState IO ([Token],Value)
termTimes = do
  t1 <- termDivision
  rest <- many (do
                  op <- timesToken
                  t2 <- termDivision
                  return ((op : (fst t2)), snd t2))
  let tokensRest= concat (fmap fst rest)

  active <- checkActive
  let result_value = if active then
                      case rest of
                          [] -> snd t1
                          _ -> calcProd ((snd t1):(fmap snd rest))
                      else Unit

  return (((fst t1) ++ tokensRest),result_value)
termDivision :: ParsecT [Token] ProgramState IO ([Token],Value)
termDivision = do
  t1 <- termRemainder
  rest <- many (do
                  op <- divideToken
                  t2 <- termRemainder
                  return ((op : (fst t2)), snd t2))
  let tokensRest= concat (fmap fst rest)

  active <- checkActive
  let result_value = if active then
                      case rest of
                          [] -> snd t1
                          _ -> calcDiv ((snd t1):(fmap snd rest))
                      else Unit

  return (((fst t1) ++ tokensRest),result_value)

termRemainder :: ParsecT [Token] ProgramState IO ([Token],Value) -- ajustar para ser associada a esquerda
termRemainder = do
  t1 <- termExponential
  rest <- many (do
                  op <- remainderToken
                  t2 <- termExponential
                  return ((op : (fst t2)), snd t2))
  let tokensRest= concat (fmap fst rest)

  active <- checkActive
  let result_value = if active then
                      case rest of
                          [] -> snd t1
                          _ -> calcRem ((snd t1):(fmap snd rest))
                      else Unit

  return (((fst t1) ++ tokensRest),result_value)

termExponential :: ParsecT [Token] ProgramState IO ([Token],Value)
termExponential = do
  t1 <- termEnd
  rest <- many (do
                  op <- exponentialToken
                  t2 <- termEnd
                  return ((op : (fst t2)), snd t2))
  let tokensRest= concat (fmap fst rest)

  active <- checkActive
  let result_value = if active then
                      case rest of
                          [] -> snd t1
                          _ -> calcExp ((snd t1):(fmap snd rest))
                      else Unit


  return (((fst t1) ++ tokensRest),result_value)

termEnd :: ParsecT [Token] ProgramState IO ([Token],Value)
termEnd = (try increment)
        <|>
        (try decrement)
        <|>
        sizeExp
        <|>
        (try recordConstructor)
        <|>
        (try functionCall)
        <|>
        containerAccess
        <|>
        (do
            id <- idToken

            s <- getState
            active <- checkActive
            idExecutionStackTop <- getExecutionStackTop
            if active then (do
                                let Token _ (Id varName) = id
                                let (_,_,v,_,_) = var_search varName idExecutionStackTop s
                                return ([id],v))
            else (return ([id],Unit))
        )
        <|>
        (try(do
            lp <- leftParentesisToken
            exp1 <- expression
            rp <- rightParentesisToken
            return ((lp : (fst exp1) ++ [rp]),snd exp1))
        )
        <|>
        listExp
        <|>
        literalExp
        <|>
        (do
            op <- minusToken
            exp1 <- termEnd

            active <- checkActive

            let result_value = if active then
                                  case snd exp1 of
                                      VInt n -> VInt (negate n)
                                      VFloat n -> VFloat (negate n)
                                      _ -> error "Operador negativo exige um valor numerico"
                              else Unit

            return ((op : fst exp1), result_value)
        )

literalExp :: ParsecT [Token] ProgramState IO ([Token],Value)
literalExp =
              (do
                nt <- nullToken
                return ([nt], VNull))
              <|>
              (do
                it<-intToken
                let Token _ (Int v) =it
                return ([it],VInt v))
              <|>
              (do
                ct <-charToken
                let Token _ (Char c) = ct
                return ([ct],VChar c))
              <|>
              (do
                bt<-boolToken
                let Token _ (Bool b) = bt
                return([bt], VBool b))
              <|>
              (do
                ft<-floatToken
                let Token _ (Float f) = ft
                return([ft], VFloat f))
              <|>
              (do
                st <- stringToken
                let Token _ (String s) = st
                return([st], (VString s)))

listExp :: ParsecT [Token] ProgramState IO ([Token],Value)
listExp = do
    lb <- leftBracketToken
    (toks, values) <- expList <|> return ([],[])
    rb <- rightBracketToken

    active <- checkActive

    return (lb : toks ++ [rb],
            if active then VList values else Unit)

sizeExp :: ParsecT [Token] ProgramState IO ([Token],Value)
sizeExp = do
    (id, lp) <- try (do
        t <- idToken
        let Token _ (Id name) = t
        if name == "size" then do
            p <- leftParentesisToken
            return (t, p)
        else parserZero)

    exp <- expression
    rp <- rightParentesisToken

    active <- checkActive

    let tokens = id : lp : fst exp ++ [rp]

    if active then
        case snd exp of
            VList values -> return (tokens, VInt (length values))
            _ -> fail "O argumento de size deve ser uma lista"
    else return (tokens, Unit)

functionCall :: ParsecT [Token] ProgramState IO ([Token],Value)
functionCall = do
                  id <- idToken
                  let Token _ (Id funcName) = id
                  rest <- paramsToCall
                  active <- checkActive
                  if active then
                                do
                                  s <- getState
                                  let (id1,pr,ct) = func_search funcName s
                                  if length (snd rest) == length pr then
                                                                      do
                                                                        pc <- getInput
                                                                        updateState(executionStack_insert (funcName,pc))
                                                                        execTopId <- getExecutionStackTop
                                                                        mapM_ (\(n, v) -> updateState (variable_insert (n, getType v, v, 0, execTopId))) (zip pr (snd rest))
                                                                        -- trecho modificado para funções sem retorno: caso n tenha executado consome dedentToken e restaura a entrada do parser
                                                                        setInput ct
                                                                        funcStmts <- stmts

                                                                        hasReturn <- hasExecutionStackTopReturnValue

                                                                        if hasReturn then do
                                                                            endFuncExeToken
                                                                            return ()
                                                                        else do
                                                                            dedentToken
                                                                            setInput pc

                                                                        value <- getExecutionStackTopValue
                                                                        s <- getState
                                                                        newState <- executionStack_pop s
                                                                        updateState(changeState newState)
                                                                        return(id:(fst rest),value)
                                  else error "A quantidade de parâmetros não está de acordo com a assinatura da função"

                  else return(id:(fst rest),Unit)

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
            state <- getState
            let (_, _, _, _, _, table) = state
            case record_create typeName
                    [(name, fieldValue) | (_, name, fieldValue) <- fields]
                    table of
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

paramsToCall :: ParsecT [Token] ProgramState IO ([Token],[Value])
paramsToCall = do
                  lp <- leftParentesisToken
                  exps <- expList <|> return ([],[])
                  rp <- rightParentesisToken
                  return (lp:(fst exps) ++ [rp], snd exps)

containerAccess :: ParsecT [Token] ProgramState IO ([Token],Value)
containerAccess = do
    id <- try (do
        i <- idToken
        lookAhead (leftBracketToken <|> dotToken)
        return i)

    acc <- many1 access

    let tokens = id : concatMap fst acc
        path = map snd acc

    active <- checkActive

    if active then do
        s <- getState
        execTopId <- getExecutionStackTop

        let Token _ (Id varName) = id
        let (_,_,v,_,_) = var_search varName execTopId s

        case accessRead v path of
            Right value -> return (tokens, value)
            Left msg -> fail msg

    else return (tokens, Unit)

access :: ParsecT [Token] ProgramState IO ([Token],Access)
access = do
    try (do
        lb <- leftBracketToken
        exp <- expression
        rb <- rightBracketToken
        return (lb : fst exp ++ [rb], IndexAccess (snd exp)))
      <|> (do
        dot <- dotToken
        field <- idToken
        let Token _ (Id name) = field
        return ([dot, field], FieldAccess name))

accessRead :: Value -> [Access] -> Either String Value
accessRead value [] = Right value
accessRead value (IndexAccess index : rest) = do
    next <- listAccess value [index]
    accessRead next rest
accessRead value (FieldAccess field : rest) = do
    next <- record_get value field
    accessRead next rest

accessUpdate :: Value -> [Access] -> Value -> TypeTable -> Either String Value
accessUpdate _ [] newValue _ = Right newValue
accessUpdate (VList values) (IndexAccess (VInt index) : rest) newValue table
    | index < 0 || index >= length values = Left "Indice fora dos limites da lista"
    | otherwise = do
        updated <- accessUpdate (values !! index) rest newValue table
        Right (VList (take index values ++ [updated] ++ drop (index + 1) values))
accessUpdate (VList _) (IndexAccess _ : _) _ _ = Left "O indice deve ser um inteiro"
accessUpdate record@(VRecord _ _) (FieldAccess field : rest) newValue table = do
    current <- record_get record field
    updated <- accessUpdate current rest newValue table
    record_update_checked record field updated table
accessUpdate _ (IndexAccess _ : _) _ _ = Left "O valor acessado nao e uma lista"
accessUpdate _ (FieldAccess _ : _) _ _ = Left "A variavel nao e um registro"


status::ParsecT [Token] ProgramState IO ([Token])
status= do
          stats <- statusToken
          s <- getState
          liftIO(print s)
          return([stats])

-- funções auxiliares
checkActive :: ParsecT [Token] ProgramState IO (Bool)
checkActive = do
                s <- getState
                let (_,_,_,active,_,_) = s
                return active

getIdent :: ParsecT [Token] ProgramState IO (Int)
getIdent = do
                s <- getState
                let (_,_,_,_,iden,_) = s
                return iden
                
getExecutionStackTop :: ParsecT [Token] ProgramState IO (String)
getExecutionStackTop = do
                s <- getState
                let (_,_,(xs,_),_,_,_) = s
                let (topR,_,_,_) = head xs
                return topR

getExecutionStackTopValue :: ParsecT [Token] ProgramState IO (Value)
getExecutionStackTopValue = do
                s <- getState
                let (_,_,(xs,_),_,_,_) = s
                let (_,_,topV,_) = head xs
                return topV

getExecutionStackTopTokens :: ParsecT [Token] ProgramState IO ([Token])
getExecutionStackTopTokens = do
                s <- getState
                let (_,_,(xs,_),_,_,_) = s
                let (_,topTk,_,_) = head xs
                return topTk

hasExecutionStackTopReturnValue :: ParsecT [Token] ProgramState IO (Bool)
hasExecutionStackTopReturnValue= do
                s <- getState
                let (_,_,(xs,_),_,_,_) = s
                let (_,_,_,topHr) = head xs
                return topHr


executionStack_pop :: ProgramState -> ParsecT [Token] ProgramState IO ProgramState
executionStack_pop (vt,ft,((id1,_,_,_):exs,n),act,iden,tt) = do
    let nvt = filter (\(_,_,_,_,s) -> s /= id1) vt -- correção remoção das variáveis locais, antes retornava a mesma tabela sem salvar as modificações 
    updateState (changeState (nvt,ft,(exs,n),act,iden,tt))
    return (nvt,ft,(exs,n),act,iden,tt)

parser :: [Token] -> IO (Either ParseError [Token])
parser = runParserT program ([],[],([("main",[],Unit,False)],0),False,0,[]) "Parsing error!"

main :: IO ()
main = do
    args <- getArgs
    let arquivo = case args of
                    (a : _) -> a
                    []      -> "../examples/codigo.txt"
    raw <- getTokens arquivo
    case layout raw of
      Left err  -> putStrLn ("[ERROR]" ++ show err)
      Right tokens -> do
       -- putStrLn (unwords [show c | Token _ c <- tokens])
        result <- parser tokens
        case result of
          Left err  -> putStrLn ("[ERROR]" ++ show err)
          Right ans -> putStrLn "[OK] programa aceito"
