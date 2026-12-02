module ParserToken where

import Scanner
import Text.Parsec
import Text.Parsec.Pos

-- parsers para os tokens
genGetToken :: TokenClass -> Token -> Maybe Token
genGetToken expectedTc t =
  let Token _ (actualTc) = t
   in if actualTc == expectedTc
        then Just t
        else Nothing

idToken :: ParsecT [Token] st IO Token
idToken = tokenPrim show update_pos get_token
  where
    get_token token@(Token p (Id x)) = Just token
    get_token _ = Nothing

semiColonToken :: ParsecT [Token] st IO Token
semiColonToken = tokenPrim show update_pos (genGetToken SemiColon)

commaToken :: ParsecT [Token] st IO Token
commaToken = tokenPrim show update_pos (genGetToken Comma)

indentToken :: ParsecT [Token] st IO Token
indentToken = tokenPrim show update_pos (genGetToken Indent)

dedentToken :: ParsecT [Token] st IO Token
dedentToken = tokenPrim show update_pos (genGetToken Dedent)

colonToken :: ParsecT [Token] st IO Token
colonToken = tokenPrim show update_pos (genGetToken Colon)

leftParentesisToken :: ParsecT [Token] st IO Token
leftParentesisToken = tokenPrim show update_pos (genGetToken LeftParentesis)

rightParentesisToken :: ParsecT [Token] st IO Token
rightParentesisToken = tokenPrim show update_pos (genGetToken RightParentesis)

leftBracketToken :: ParsecT [Token] st IO Token
leftBracketToken = tokenPrim show update_pos (genGetToken LeftBracket)

rightBracketToken :: ParsecT [Token] st IO Token
rightBracketToken = tokenPrim show update_pos (genGetToken RightBracket)

dotToken :: ParsecT [Token] st IO Token
dotToken = tokenPrim show update_pos (genGetToken Dot)

nullToken :: ParsecT [Token] st IO Token
nullToken = tokenPrim show update_pos (genGetToken NullLiteral)

assignToken :: ParsecT [Token] st IO Token
assignToken = tokenPrim show update_pos (genGetToken Assign)

returnToken :: ParsecT [Token] st IO Token
returnToken = tokenPrim show update_pos (genGetToken Return)

funcToken :: ParsecT [Token] st IO Token
funcToken = tokenPrim show update_pos (genGetToken Func)

defineTypeToken :: ParsecT [Token] st IO Token
defineTypeToken = tokenPrim show update_pos (genGetToken DefineType)

ifToken :: ParsecT [Token] st IO Token
ifToken = tokenPrim show update_pos (genGetToken If)

elseToken :: ParsecT [Token] st IO Token
elseToken = tokenPrim show update_pos (genGetToken Else)

elseIfToken :: ParsecT [Token] st IO Token
elseIfToken = tokenPrim show update_pos (genGetToken ElseIf)

thenToken :: ParsecT [Token] st IO Token
thenToken = tokenPrim show update_pos (genGetToken Then)

whileToken :: ParsecT [Token] st IO Token
whileToken = tokenPrim show update_pos (genGetToken While)

doToken :: ParsecT [Token] st IO Token
doToken = tokenPrim show update_pos (genGetToken Do)

printToken :: ParsecT [Token] st IO Token
printToken = tokenPrim show update_pos (genGetToken Print)

inputToken :: ParsecT [Token] st IO Token
inputToken = tokenPrim show update_pos (genGetToken Input)

greaterToken :: ParsecT [Token] st IO Token
greaterToken = tokenPrim show update_pos (genGetToken Greater)

greaterEqToken :: ParsecT [Token] st IO Token
greaterEqToken = tokenPrim show update_pos (genGetToken GreaterEq)

lessToken :: ParsecT [Token] st IO Token
lessToken = tokenPrim show update_pos (genGetToken Less)

lessEqToken :: ParsecT [Token] st IO Token
lessEqToken = tokenPrim show update_pos (genGetToken LessEq)

equalToken :: ParsecT [Token] st IO Token
equalToken = tokenPrim show update_pos (genGetToken Equal)

orToken :: ParsecT [Token] st IO Token
orToken = tokenPrim show update_pos (genGetToken Or)

andToken :: ParsecT [Token] st IO Token
andToken = tokenPrim show update_pos (genGetToken And)

plusToken :: ParsecT [Token] st IO Token
plusToken = tokenPrim show update_pos (genGetToken Plus)

minusToken :: ParsecT [Token] st IO Token
minusToken = tokenPrim show update_pos (genGetToken Minus)

timesToken :: ParsecT [Token] st IO Token
timesToken = tokenPrim show update_pos (genGetToken Times)

divideToken :: ParsecT [Token] st IO Token
divideToken = tokenPrim show update_pos (genGetToken Divide)

remainderToken :: ParsecT [Token] st IO Token
remainderToken = tokenPrim show update_pos (genGetToken Remainder)

exponentialToken :: ParsecT [Token] st IO Token
exponentialToken = tokenPrim show update_pos (genGetToken Exponential)

incrementToken :: ParsecT [Token] st IO Token
incrementToken = tokenPrim show update_pos (genGetToken Increment)

decrementToken :: ParsecT [Token] st IO Token
decrementToken = tokenPrim show update_pos (genGetToken Decrement)

statusToken :: ParsecT [Token] st IO Token
statusToken = tokenPrim show update_pos (genGetToken Status)

endFuncExeToken :: ParsecT [Token] st IO Token
endFuncExeToken = tokenPrim show update_pos (genGetToken EndFuncExe)

intToken :: ParsecT [Token] st IO Token
intToken = tokenPrim show update_pos get_token
  where
    get_token token@(Token _ (Int x)) = Just token
    get_token _ = Nothing

charToken :: ParsecT [Token] st IO Token
charToken = tokenPrim show update_pos get_token
  where
    get_token token@(Token _ (Char x)) = Just token
    get_token _ = Nothing

boolToken :: ParsecT [Token] st IO Token
boolToken = tokenPrim show update_pos get_token
  where
    get_token token@(Token _ (Bool x)) = Just token
    get_token _ = Nothing

floatToken :: ParsecT [Token] st IO Token
floatToken = tokenPrim show update_pos get_token
  where
    get_token token@(Token _ (Float x)) = Just token
    get_token _ = Nothing

stringToken :: ParsecT [Token] st IO Token
stringToken = tokenPrim show update_pos get_token
  where
    get_token token@(Token _ (String x)) = Just token
    get_token _ = Nothing

typeToken :: ParsecT [Token] st IO Token
typeToken = tokenPrim show update_pos get_token
  where
    get_token token@(Token _ (Type x)) = Just token
    get_token _ = Nothing

update_pos :: SourcePos -> Token -> [Token] -> SourcePos
update_pos sp _ (Token (AlexPn _ line col) _ : _) = newPos (sourceName sp) line col
update_pos pos _ [] = pos
