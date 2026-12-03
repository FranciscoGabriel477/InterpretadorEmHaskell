#!/usr/bin/env bash
set -u

BIN="./interpretador"

if [[ ! -x "$BIN" ]]; then
    echo "Executavel '$BIN' nao encontrado. Compile antes com:"
    echo "  alex Scanner.x && ghc -O2 --make Parser.hs -o interpretador"
    exit 1
fi

TMP_DIR="$(mktemp -d)"
trap 'rm -rf "$TMP_DIR"' EXIT

PASSADOS=0
TOTAL=0

verificar_erro() {
    local nome="$1"
    local categoria="$2"
    local trecho="$3"
    local codigo="$4"
    local arquivo="$TMP_DIR/${nome}.txt"

    TOTAL=$((TOTAL + 1))
    printf "%s\n" "$codigo" > "$arquivo"

    local saida
    saida="$("$BIN" "$arquivo" 2>&1)"

    if [[ "$saida" == *"[$categoria]"* && "$saida" == *"$trecho"* ]]; then
        PASSADOS=$((PASSADOS + 1))
        printf "[PASS] %-38s -> %s\n" "$nome" "$saida"
    else
        printf "[FAIL] %-38s\n" "$nome"
        printf "       Esperado: [%s] ... %s\n" "$categoria" "$trecho"
        printf "       Obtido:   %s\n" "$saida"
    fi
}

echo "=== 1. ERROS LEXICOS ==="

verificar_erro "L01_simbolo_invalido" \
    "Erro Lexico" \
    "Simbolo ou token invalido proximo a '@'" \
'func main()
    x = 10 @ 2'

verificar_erro "L02_string_nao_fechada" \
    "Erro Lexico" \
    "Simbolo ou token invalido" \
'func main()
    texto = "string sem fechamento'

echo ""
echo "=== 2. ERROS SINTATICOS ==="

verificar_erro "S01_if_sem_endif" \
    "Erro Sintatico" \
    "esperado" \
'func main()
    if true then
        print 1'

verificar_erro "S02_if_sem_then" \
    "Erro Sintatico" \
    "esperado" \
'func main()
    if true
        print 1
    endif'

verificar_erro "S03_parentese_nao_fechado" \
    "Erro Sintatico" \
    "esperado" \
'func main()
    x = (1 + 2
    print x'

verificar_erro "S04_while_sem_do" \
    "Erro Sintatico" \
    "esperado" \
'func main()
    while true
        print 1
    endwhile'

echo ""
echo "=== 3. ERROS SEMANTICOS ==="

verificar_erro "SM01_variavel_nao_declarada" \
    "Erro Semantico" \
    "Variavel nao declarada: 'xNaoDeclarada'" \
'func main()
    print xNaoDeclarada'

verificar_erro "SM02_reatribuicao_tipo_incompativel" \
    "Erro Semantico" \
    "Incompatibilidade de tipos: esperado IntType, recebido StringType" \
'func main()
    x = 10
    x = "texto"'

verificar_erro "SM03_soma_tipos_incompativeis" \
    "Erro Semantico" \
    "Operacao '+' invalida entre IntType e StringType" \
'func main()
    x = 10 + "abc"'

verificar_erro "SM04_condicao_if_nao_booleana" \
    "Erro Semantico" \
    "Condicao do 'if' deve ser booleana; recebido IntType" \
'func main()
    if 123 then
        print "ok"
    endif'

verificar_erro "SM05_condicao_while_nao_booleana" \
    "Erro Semantico" \
    "Condicao do 'while' deve ser booleana; recebido StringType" \
'func main()
    while "verdadeiro" do
        print 1
    endwhile'

verificar_erro "SM06_funcao_nao_declarada" \
    "Erro Semantico" \
    "Subprograma nao declarado: 'inexistente'" \
'func main()
    inexistente(1, 2)'

verificar_erro "SM07_aridade_incorreta" \
    "Erro Semantico" \
    "Numero incorreto de argumentos na chamada de 'soma': esperado 2, recebido 1" \
'func soma(a, b)
    return a + b

func main()
    r = soma(10)'

verificar_erro "SM08_ref_com_rvalue" \
    "Erro Semantico" \
    "Parametro por referencia 'n' exige uma variavel (L-value) como argumento" \
'func dobrar(&n)
    n = n * 2

func main()
    dobrar(5)'

verificar_erro "SM09_ref_em_parametro_por_valor" \
    "Erro Semantico" \
    "Argumento por referencia '&x' passado para parametro por valor 'n'" \
'func exibir(n)
    print n

func main()
    x = 10
    exibir(&x)'

verificar_erro "SM10_return_fora_de_funcao" \
    "Erro Semantico" \
    "Comando 'return' nao permitido fora de um subprograma" \
'x = 10
return x'

verificar_erro "SM11_campo_obrigatorio_ausente" \
    "Erro Semantico" \
    "Campo obrigatorio 'y' ausente na construcao de 'Ponto'" \
'type Ponto
    x : int
    y : int

func main()
    p = Ponto(x = 10)'

verificar_erro "SM12_campo_tipo_incompativel" \
    "Erro Semantico" \
    "Incompatibilidade de tipos: esperado IntType, recebido StringType" \
'type Ponto
    x : int
    y : int

func main()
    p = Ponto(x = "errado", y = 20)'

verificar_erro "SM13_campo_inexistente" \
    "Erro Semantico" \
    "Campo 'z' nao encontrado no registro de tipo 'Ponto'" \
'type Ponto
    x : int
    y : int

func main()
    p = Ponto(x = 1, y = 2)
    print p.z'

verificar_erro "SM14_funcao_duplicada" \
    "Erro Semantico" \
    "Subprograma 'f' ja declarado" \
'func f()
    return 1

func f()
    return 2'

verificar_erro "SM15_atribuicao_multipla_desbalanceada" \
    "Erro Semantico" \
    "Quantidade de variaveis diferente da quantidade de valores na atribuicao" \
'func main()
    a, b = 10'

echo ""
echo "=== 4. ERROS DE EXECUCAO ==="

verificar_erro "EX01_divisao_por_zero" \
    "Erro de Execucao" \
    "Divisao por zero" \
'func main()
    x = 10 / 0'

verificar_erro "EX02_modulo_por_zero" \
    "Erro de Execucao" \
    "Modulo por zero" \
'func main()
    x = 10 % 0'

verificar_erro "EX03_indice_lista_fora_limites" \
    "Erro de Execucao" \
    "Indice fora dos limites da lista: 5" \
'func main()
    lista = [10, 20, 30]
    print lista[5]'

verificar_erro "EX04_remove_indice_negativo" \
    "Erro de Execucao" \
    "Indice fora dos limites da lista: -1" \
'func main()
    lista = [10, 20]
    remove(lista, -1)'

verificar_erro "EX05_acesso_campo_em_null" \
    "Erro de Execucao" \
    "Tentativa de acessar o campo 'valor' em uma referencia nula (null)" \
'type No
    valor : int
    prox : No

func main()
    n = null
    print n.valor'

verificar_erro "EX06_expoente_inteiro_negativo" \
    "Erro de Execucao" \
    "Expoente negativo nao suportado para potencia inteira" \
'func main()
    x = 2 ^ -3'

verificar_erro "EX07_coercao_string_invalida" \
    "Erro de Execucao" \
    "Coercao invalida de string 'nao_numerico' para int" \
'func main()
    x = int("nao_numerico")'

echo ""
echo "PASSADOS: $PASSADOS / $TOTAL"

if [[ "$PASSADOS" -eq "$TOTAL" ]]; then
    echo "ALL_ERROR_TESTS_PASSED"
    exit 0
else
    echo "SOME_ERROR_TESTS_FAILED"
    exit 1
fi