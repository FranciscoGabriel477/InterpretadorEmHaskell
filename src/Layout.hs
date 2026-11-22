module Layout (layout) where

import Scanner

layout :: [Token] -> Either String [Token]
layout ts = go [1] 0 ts
  where
    go :: [Int] -> Int -> [Token] -> Either String [Token]
    go pilha _ [] =
      Right [Token eofPos Dedent | _ <- tail pilha]
    go pilha ultimaLinha (t@(Token pos@(AlexPn _ linha col) _) : resto)
      | linha == ultimaLinha =
          (t :) <$> go pilha ultimaLinha resto
      | col == topo =
          (t :) <$> go pilha linha resto
      | col > topo =
          (\r -> Token pos Indent : t : r) <$> go (col : pilha) linha resto
      | otherwise =
          let (fechados, pilha') = span (> col) pilha
              dedents = [Token pos Dedent | _ <- fechados]
           in if head pilha' == col
                then (\r -> dedents ++ t : r) <$> go pilha' linha resto
                else
                  Left
                    ( "Erro de indentacao na linha "
                        ++ show linha
                        ++ ": a coluna "
                        ++ show col
                        ++ " nao corresponde a nenhum bloco aberto"
                    )
      where
        topo = head pilha

    eofPos = case reverse ts of
      (Token p _ : _) -> p
      [] -> AlexPn 0 1 1
