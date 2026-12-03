# Interpretador em Haskell

Interpretador desenvolvido em Haskell utilizando Alex para análise léxica e Parsec para análise sintática.

## Pré-requisitos

Para compilar e executar o interpretador, é necessário possuir:

- GHC (Glasgow Haskell Compiler);
- Alex (gerador de analisadores léxicos);
- Parsec (biblioteca de análise sintática).

No Ubuntu, as ferramentas podem ser instaladas utilizando:

```bash
sudo apt update
sudo apt install ghc alex
```

## Compilação

Acesse a pasta src do projeto:

```bash
cd src
```

Gere o analisador léxico a partir do arquivo Scanner.x:

```bash
alex Scanner.x
```

Compile o interpretador:

```bash
ghc --make Parser.hs -o parser
```

Após a compilação, será gerado o executável parser.

## Execução

Para executar um programa, informe o caminho do arquivo que contém o código-fonte:

```bash
./parser ../examples/problema1.txt
```

Caso nenhum argumento seja informado, o interpretador utilizará o arquivo ../examples/codigo.txt por padrão:

```bash
./parser
```

## Exemplo de programa

```python
func soma(a, b)
    return a + b

func main()
    x = 10
    y = 20
    print soma(x, y)
```

Saída esperada:

```text
30
[OK] programa aceito
```

## Visualização do estado do interpretador

O comando status permite visualizar o estado interno do interpretador durante a execução de um programa.

```python
func main()
    x = 10
    y = 20
    status
```

São apresentadas as seguintes informações:

- Tabela de símbolos;
- Tabela de funções;
- Pilha de execução e contador de chamadas;
- Indicador de execução;
- Nível de indentação;
- Tabela de tipos definidos pelo usuário.

Esse comando auxilia na depuração e na compreensão do funcionamento interno do interpretador.