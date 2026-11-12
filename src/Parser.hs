{- HLINT ignore "Redundant lambda" -}
module Main (main) where

import Scanner
import Text.Parsec
import Text.Parsec.Pos
import ParserToken

-- não terminais
program :: ParsecT [Token] st IO [Token]
program = do
            fs <- funcDecls
            eof
            return fs

funcDecls :: ParsecT [Token] st IO [Token]
funcDecls = do
               f <- funcDecl
               fs <- funcDecls <|> return []
               return (f ++ fs)

funcDecl :: ParsecT [Token] st IO [Token]
funcDecl = do
              ft <- funcToken
              id <- idToken
              pa <- funcParams
              sts <- stmts
              return (ft:id:pa ++ sts)

funcParams :: ParsecT [Token] st IO [Token]
funcParams = do
                p1 <- leftParentesisToken
                ids <- iDs <|> return []
                p2 <- rightParentesisToken
                return (p1:ids ++ [p2])

iDs :: ParsecT [Token] st IO [Token]
iDs = do  
          id <- idToken
          rest <- many (
             do
              co <- commaToken 
              cont <- iDs
              return(co:cont))
          return (id:concat rest)

stmts :: ParsecT [Token] st IO [Token]
stmts =  do 
            st <- stmt
            rest <- stmts <|> return []
            return (st++rest)



stmt :: ParsecT [Token] st IO [Token]
stmt = (try assignment) <|> loop <|> decision <|> returnStmt <|> (try increment) <|> (try decrement) <|> (try functionCall)

assignment :: ParsecT [Token] st IO [Token]
assignment = do
          ids <- iDs
          as <- assignToken
          exps <- expressions
          return (ids ++ [as] ++ exps)

loop :: ParsecT [Token] st IO [Token]
loop = do
          wt <- whileToken
          exp <- expression
          dt <- doToken
          sts <- stmts
          return (wt:exp ++ dt:sts)

decision :: ParsecT [Token] st IO [Token]
decision =do
            ift <- ifToken
            exp <- expression
            tt <- thenToken
            sts <- stmts
          
            elsePart <- (do
                            eif<- many (do
                                          eift <- elseIfToken
                                          exp <- expression
                                          sts <-stmts
                                          return(eift:exp ++ sts))
                            et <- elseToken
                            sts <- stmts
                            return (concat eif ++ et:sts))
                        <|> return []
            return (ift:exp ++ tt:sts ++ elsePart)

returnStmt :: ParsecT [Token] st IO [Token]
returnStmt = do 
               rt <- returnToken
               exp <- expression
               return(rt:exp)

increment :: ParsecT [Token] st IO [Token]
increment = (do 
               it <- incrementToken
               idt <- idToken
               return(it:[idt]))
            <|>
            (do 
               idt <- idToken
               it <- incrementToken
               return(idt:[it]))
               
decrement :: ParsecT [Token] st IO [Token]
decrement = (do 
               dt <- decrementToken
               id <- idToken
               return(dt:[id]))
            <|>
            (do 
               id <- idToken
               dt <- decrementToken
               return(id:[dt]))

expression :: ParsecT [Token] st IO [Token]
expression = do
  t1 <- term1
  rest <- many (do
                  op <- orToken
                  t2 <- term1
                  return (op : t2))
  return (t1 ++ concat rest)

term1 :: ParsecT [Token] st IO [Token]
term1 = do
  t1 <- term2
  rest <- many (do
                  op <- andToken
                  t2 <- term2
                  return (op : t2))
  return (t1 ++ concat rest)

term2 :: ParsecT [Token] st IO [Token]
term2 = do
  t1 <- term3
  rest <- many (do
                  op <- lessToken <|> lessEqToken <|> greaterToken <|> greaterEqToken <|> equalToken
                  t2 <- term3
                  return (op:t2))
  return (t1 ++ concat rest)

term3 :: ParsecT [Token] st IO [Token]
term3 = do
  t1 <- term4
  rest <- many (do
                  op <- plusToken <|> minusToken
                  t2 <- term4
                  return (op:t2))
  return (t1 ++ concat rest)

term4 :: ParsecT [Token] st IO [Token]
term4 = do
  t1 <- term5
  rest <- many (do
                  op <- timesToken <|> divideToken <|> remainderToken
                  t2 <- term5
                  return (op : t2))
  return (t1 ++ concat rest)

term5 :: ParsecT [Token] st IO [Token]
term5 = do
  t1 <- term6
  rest <- many (do
                  op <- exponentialToken
                  t2 <- term6
                  return (op : t2))
  return (t1 ++ concat rest)

term6 :: ParsecT [Token] st IO [Token]
term6 = (try increment)
        <|>
        (try decrement)
        <|>
        (try functionCall)
        <|>
        (try containerAccess)
        <|>
        (do
            id <- idToken
            return [id]
        )
        <|>
        (try(do
            lp <- leftParentesisToken
            exp1 <- expression
            rp <- rightParentesisToken
            return (lp : exp1 ++ [rp]))
        )
        <|>
        literalExp
        <|>
        (do
            op <- minusToken
            exp1 <- expression
            return (op : exp1)
        )

literalExp :: ParsecT [Token] st IO [Token]
literalExp = do
              lit <- intToken <|> charToken <|> boolToken <|> floatToken <|> stringToken
              return [lit]

functionCall :: ParsecT [Token] st IO [Token]
functionCall = do 
                  id <- idToken
                  rest <- paramsToCall
                  return(id:rest)

paramsToCall :: ParsecT [Token] st IO [Token]
paramsToCall = do
                  lp <- leftParentesisToken
                  exps <- expressions <|> return []
                  rp <- rightParentesisToken
                  return ( lp:exps ++ [rp])

expressions  :: ParsecT [Token] st IO [Token]
expressions = 
              do
              exp <- expression
              rest <- many (do
                    co <- commaToken
                    exp1 <- expressions
                    return (co:exp1))
              return(exp ++ concat rest)

containerAccess ::ParsecT [Token] st IO [Token]
containerAccess = do 
                    id <- idToken
                    acc <- access
                    return (id:acc)

access ::ParsecT [Token] st IO [Token]
access = do
          lb <- leftBracketToken
          exp1 <- expression
          rb <- rightBracketToken
          rest <- many access
          return(lb:exp1 ++ [rb] ++ concat rest)



parser :: [Token] -> IO (Either ParseError [Token])
parser = runParserT program [] "Parsing error!"

main :: IO ()
main = do
    tokens <- getTokens "../examples/codigo.txt"
    result <- parser tokens
    case result of
      { Left err -> print err;
        Right ans -> print ans
      }