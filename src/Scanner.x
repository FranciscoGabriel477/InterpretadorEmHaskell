{
module Scanner where

import System.IO
}

%wrapper "posn"

$digit = 0-9
$alpha = [a-zA-Z]

tokens :-

  $white+                                ;
  "##".*                                 ;
  func                                   { \p s -> Token p Func }
  type                                   { \p s -> Token p DefineType }
  "&"                                    { \p s -> Token p Ref }
  ","                                    { \p s -> Token p Comma }
  ":"                                    { \p s -> Token p Colon }
  "."                                    { \p s -> Token p Dot }
  "("                                    { \p s -> Token p LeftParentesis }
  ")"                                    { \p s -> Token p RightParentesis }
  "["                                    { \p s -> Token p LeftBracket }
  "]"                                    { \p s -> Token p RightBracket }
  int                                    { \p s -> Token p (Type s) }
  char                                   { \p s -> Token p (Type s) }
  float                                  { \p s -> Token p (Type s) }
  bool                                   { \p s -> Token p (Type s) }
  string                                 { \p s -> Token p (Type s) }
  if                                     { \p s -> Token p If }
  endif                                  { \p s -> Token p EndIf }
  else                                   { \p s -> Token p Else }
  elif                                   { \p s -> Token p ElseIf }
  then                                   { \p s -> Token p Then }
  while                                  { \p s -> Token p While }
  endwhile                               { \p s -> Token p EndWhile }
  do                                     { \p s -> Token p Do }
  print                                  { \p s -> Token p Print }
  input                                  { \p s -> Token p Input }
  status                                 { \p s -> Token p Status }
  return                                 { \p s -> Token p Return }
  or                                     { \p s -> Token p Or }
  and                                    { \p s -> Token p And }
  not                                    { \p s -> Token p Not }
  \>=                                    { \p s -> Token p GreaterEq }
  \<=                                    { \p s -> Token p LessEq }
  \==                                    { \p s -> Token p Equal }
  \!=                                    { \p s -> Token p NotEqual }
  \>                                     { \p s -> Token p Greater }
  \<                                     { \p s -> Token p Less }
  =                                      { \p s -> Token p Assign }
  \+\+                                   { \p s -> Token p Increment }
  \-\-                                   { \p s -> Token p Decrement }
  \+                                     { \p s -> Token p Plus }
  \-                                     { \p s -> Token p Minus }
  \*                                     { \p s -> Token p Times }
  \/                                     { \p s -> Token p Divide }
  \%                                     { \p s -> Token p Remainder }
  \^                                     { \p s -> Token p Exponential }
  true                                   { \p s -> Token p (Bool True) }
  false                                  { \p s -> Token p (Bool False) }
  null                                   { \p s -> Token p NullLiteral }
  $digit+ "." $digit+                    { \p s -> Token p (Float (read s)) }
  $digit+                                { \p s -> Token p (Int (read s)) }
  $alpha [$alpha $digit \_ \']*          { \p s -> Token p (Id s) }
  \' [^'\n] \'                           { \p s -> Token p (Char (s !! 1)) }
  \" [^\"\n]* \"                         { \p s -> Token p (String (drop 1 (take (length s - 1) s))) }

{

data Token =
    Token AlexPosn TokenClass
    deriving (Eq, Show)

data TokenClass =
  Func |
  DefineType |
  Ref |
  Comma |
  Colon |
  Dot |
  While |
  EndWhile |
  Do |
  LeftParentesis |
  RightParentesis |
  LeftBracket |
  RightBracket |
  Assign |
  Return |
  And |
  Or |
  Not |
  If |
  EndIf |
  Else |
  ElseIf |
  Then |
  Print |
  Input |
  Status |
  Greater |
  GreaterEq |
  Less |
  LessEq |
  Equal |
  NotEqual |
  Plus |
  Minus |
  Times |
  Divide |
  Remainder |
  Exponential |
  Increment |
  Decrement |
  NullLiteral |
  Type String |
  Id String |
  Int Int |
  Bool Bool |
  Float Float |
  Char Char |
  String String
  deriving (Eq, Show)

data ErrorKind
  = ErroLexico
  | ErroSintatico
  | ErroSemantico
  | ErroExecucao
  deriving (Eq, Read, Show)

data InterpreterError = InterpreterError
  { errKind    :: ErrorKind
  , errPos     :: Maybe (Int, Int)
  , errMessage :: String
  } deriving (Eq, Show)

errorKindLabel :: ErrorKind -> String
errorKindLabel ErroLexico    = "Erro Lexico"
errorKindLabel ErroSintatico = "Erro Sintatico"
errorKindLabel ErroSemantico = "Erro Semantico"
errorKindLabel ErroExecucao  = "Erro de Execucao"

formatInterpreterError :: FilePath -> InterpreterError -> String
formatInterpreterError filePath (InterpreterError kind mPos msg) =
  let loc = case mPos of
              Just (linha, coluna) -> " (linha " ++ show linha ++ ", coluna " ++ show coluna ++ ")"
              Nothing              -> ""
   in "[" ++ errorKindLabel kind ++ "] " ++ filePath ++ loc ++ ": " ++ msg

scanTokens :: String -> Either InterpreterError [Token]
scanTokens str = go (alexStartPos, '\n', [], str)
  where
    go inp@(pos, _, _, s) =
      case alexScan inp 0 of
        AlexEOF -> Right []
        AlexError (AlexPn _ line col, _, _, rest) ->
          let detalhe = case rest of
                          (c:_) -> " proximo a '" ++ [c] ++ "'"
                          []    -> " no fim do arquivo"
           in Left (InterpreterError ErroLexico (Just (line, col)) ("Simbolo ou token invalido" ++ detalhe))
        AlexSkip inp' _ -> go inp'
        AlexToken inp' len act -> do
          rest <- go inp'
          Right (act pos (take len s) : rest)

getTokens :: FilePath -> IO (Either InterpreterError [Token])
getTokens fn = do
  fh <- openFile fn ReadMode
  s <- hGetContents fh
  return (scanTokens s)
}