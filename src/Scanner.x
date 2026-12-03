{
module Scanner where

import System.IO -- manipulação de arquivos
}

%wrapper "posn"

$digit = 0-9      -- digits
$alpha = [a-zA-Z] -- alphabetic characters

tokens :-

  $white+                                ;
  "##".*                                 ;
  type                                   { \p s -> Token p DefineType}
  func                                   { \p s -> Token p Func}
  status                                   { \p s -> Token p Status}
  var                                    { \p s -> Token p Var}
  :                                      { \p s -> Token p Colon}
  \.                                     { \p s -> Token p Dot}
  null                                   { \p s -> Token p NullLiteral}
  ","                                    { \p s -> Token p Comma}
  ";"                                    { \p s -> Token p SemiColon}
  "("                                    { \p s -> Token p LeftParentesis}
  ")"                                    { \p s -> Token p RightParentesis}
  "["                                    { \p s -> Token p LeftBracket}
  "]"                                    { \p s -> Token p RightBracket}
  int                                    { \p s -> Token p (Type s)}
  char                                   { \p s -> Token p (Type s)}
  float                                  { \p s -> Token p (Type s)}
  bool                                   { \p s -> Token p (Type s)}
  string                                 { \p s -> Token p (Type s)}
  =                                      { \p s -> Token p Assign}
  if                                     { \p s -> Token p If}
  else                                   { \p s -> Token p Else}
  elif                                   { \p s -> Token p ElseIf}
  then                                   { \p s -> Token p Then}
  while                                  { \p s -> Token p While}
  do                                     { \p s -> Token p Do}
  print                                  { \p s -> Token p Print}
  input                                  { \p s -> Token p Input}
  return                                 { \p s -> Token p Return}
  or                                     { \p s -> Token p Or}
  and                                    { \p s -> Token p And}
  \>                                     { \p s -> Token p Greater}
  \<                                     { \p s -> Token p Less   }
  \>=                                    { \p s -> Token p GreaterEq}
  \<=                                    { \p s -> Token p LessEq}
  \==                                    { \p s -> Token p Equal}
  \+                                     { \p s -> Token p Plus}
  \-                                     { \p s -> Token p Minus}
  \*                                     { \p s -> Token p Times}
  \/                                     { \p s -> Token p Divide}
  \%                                     { \p s -> Token p Remainder}
  \^                                     { \p s -> Token p Exponential}
  \++                                    { \p s -> Token p Increment}
  \-\-                                   { \p s -> Token p Decrement}
  true                                   { \p s -> Token p (Bool True)}
  false                                  { \p s -> Token p (Bool False)}
  $digit+                                { \p s -> Token p (Int (read s))}
  $digit+ "." $digit+                    { \p s -> Token p (Float (read s))}
  $alpha [$alpha $digit \_ \']*          { \p s -> Token p (Id s)}
  \' $alpha \'                           { \p s -> Token p (Char (s !! 1))}
  \" [$alpha $digit \x20 \! \? \. \, \: \; \_ \' \- \( \) \[ \]]* \" { \p s -> Token p (String (init (tail s))) }
  .                                      { lexicalError }

{

-- Each action has type :: String -> Token

-- The token type:
data Token =
    Token AlexPosn TokenClass
    deriving (Eq,Show)

-- The token class type:
data TokenClass =
  DefineType |
  Func |
  Indent |
  Dedent |
  EndFuncExe |
  Status |
  Var |
  Colon |
  SemiColon |
  Comma |
  While |
  Do |
  LeftParentesis |
  RightParentesis |
  LeftBracket |
  RightBracket |
  Dot |
  NullLiteral |
  Assign |
  Return |
  And |
  Or |
  If |
  Else |
  ElseIf |
  Then |
  Print |
  Input |
  Greater |
  GreaterEq |
  Less |
  LessEq |
  Equal |
  Plus |
  Minus |
  Times |
  Divide |
  Remainder |
  Exponential |
  Increment |
  Decrement |
  Type String |
  Id String |
  Int Int |
  Bool Bool |
  Float Float |
  Char Char |
  String String
  deriving (Eq,Show)
getTokens fn = do
                  fh <- openFile fn ReadMode;
                  s <- hGetContents fh;
                  return (alexScanTokens s)

lexicalError :: AlexPosn -> String -> Token
lexicalError (AlexPn _ line column) s =
    error ("[ERRO LEXICO] Caractere invalido " ++ show s ++
           " na linha " ++ show line ++
           ", coluna " ++ show column)
}
