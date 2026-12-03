#!/usr/bin/env bash
set -u

# Resolve o diretório real do script independentemente de onde for executado
SOURCE="${BASH_SOURCE[0]}"
while [ -L "$SOURCE" ]; do
    DIR="$(cd -P "$(dirname "$SOURCE")" >/dev/null 2>&1 && pwd)"
    SOURCE="$(readlink "$SOURCE")"
    [[ "$SOURCE" != /* ]] && SOURCE="$DIR/$SOURCE"
done
SCRIPT_DIR="$(cd -P "$(dirname "$SOURCE")" >/dev/null 2>&1 && pwd)"

EXE="$SCRIPT_DIR/interpretador"
TEST_SUITE="$SCRIPT_DIR/testbench.txt"

if [[ ! -f "$TEST_SUITE" ]]; then
    echo "Arquivo '$TEST_SUITE' nao encontrado."
    exit 1
fi

needs_build=0
if [[ ! -x "$EXE" ]]; then
    needs_build=1
else
    for src in "$SCRIPT_DIR/Scanner.x" "$SCRIPT_DIR/ParserToken.hs" "$SCRIPT_DIR/State.hs" "$SCRIPT_DIR/Parser.hs"; do
        if [[ -f "$src" && "$src" -nt "$EXE" ]]; then
            needs_build=1
            break
        fi
    done
fi

if [[ "$needs_build" -eq 1 ]]; then
    echo "Compilando interpretador em $SCRIPT_DIR..."
    if ! (cd "$SCRIPT_DIR" && alex Scanner.x && ghc -O2 Parser.hs Scanner.hs ParserToken.hs State.hs -o interpretador); then
        echo "Falha na compilacao do interpretador."
        exit 1
    fi
fi

total=0
passed=0

assert_positive() {
    local item="$1"
    local name="$2"
    local file="$3"
    local stdin_data="$4"
    local expected="$5"
    ((total++))

    local output
    output=$(printf "%b" "$stdin_data" | "$EXE" "$file" 2>&1)
    if grep -Fq "$expected" <<< "$output" && ! grep -Fq "FAIL:" <<< "$output"; then
        echo "[PASS] [$item] $name"
        ((passed++))
    else
        echo "[FAIL] [$item] $name"
        echo "$output"
    fi
}

assert_negative() {
    local item="$1"
    local name="$2"
    local pattern="$3"
    local code="$4"
    ((total++))

    local tmp_file
    tmp_file=$(mktemp "${TMPDIR:-/tmp}/${name}.XXXXXX.txt")
    printf "%s\n" "$code" > "$tmp_file"

    local output
    output=$("$EXE" "$tmp_file" 2>&1)
    rm -f "$tmp_file"

    if grep -Eq "$pattern" <<< "$output"; then
        echo "[PASS] [$item] $name"
        ((passed++))
    else
        echo "[FAIL] [$item] $name (esperado padrao: '$pattern')"
        echo "$output"
    fi
}

# Suíte positiva completa (2.C, 2.D, 3.A, 4.D, condicionais, laços, listas, E/S)
assert_positive \
    "2.C/2.D/3.A/4.D" \
    "suite_completa_funcionalidades" \
    "$TEST_SUITE" \
    "42\n3.14\nTrue\n'Z'\nNatal\n" \
    "ALL_TESTS_PASSED"

# [1.A] Detecção de erros léxicos
assert_negative "1.A" "erro_lexico_caractere_invalido" "lexical error" '
func main()
    x = 10 @ 2
'

# [1.B] Detecção de erros sintáticos
assert_negative "1.B" "erro_sintatico_if_sem_then" "Parsing error" '
func main()
    if 1 < 2
        print 1
    endif
'

assert_negative "1.B" "erro_sintatico_return_fora_de_funcao" "fora de um subprograma" '
return 10
'

# [2.A] Variáveis omitidas - detectar erros
assert_negative "2.A" "variavel_omitida_nao_declarada" "Variavel nao declarada" '
func main()
    print variavelInexistente
'

# [2.B] Entidades duplicadas no mesmo escopo
assert_negative "2.B" "parametro_duplicado_mesmo_escopo" "declarado em duplicidade" '
func soma(a, a)
    return a + a

func main()
    print soma(1, 2)
'

assert_negative "2.B" "subprograma_duplicado_mesmo_escopo" "ja declarado" '
func f()
    print 1

func f()
    print 2
'

# [3.B] Misturar tipos incompatíveis e detectar erros
assert_negative "3.B" "tipos_incompativeis_aritmetica" "Operacao '\+' invalida" '
func main()
    x = 10 + "texto"
'

assert_negative "3.B" "tipos_incompativeis_relacional" "Operacao relacional '<' invalida" '
func main()
    if 10 < "texto" then
        print 1
    endif
'

assert_negative "3.B" "tipos_incompativeis_logica" "Operacao 'and' requer operandos booleanos" '
func main()
    if 1 and true then
        print 1
    endif
'

assert_negative "3.B" "tipos_incompativeis_menos_unario" "Operador unario '-' invalido" '
func main()
    x = -"texto"
'

assert_negative "3.B" "tipos_incompativeis_reatribuicao" "Erro de tipo: esperado IntType" '
func main()
    x = 10
    x = "texto"
'

assert_negative "3.B" "tipos_incompativeis_narrowing_float_para_int" "Erro de tipo: esperado IntType" '
func main()
    x = 10
    x = 3.5
'

assert_negative "3.B" "coercao_explicita_invalida" "Coercao invalida" '
func main()
    x = int("nao_numero")
'

assert_negative "3.B" "indice_lista_fora_da_faixa" "Indice fora dos limites" '
func main()
    v = [10, 20]
    print v[5]
'

# [4.A] Suprimir parâmetros na chamada
assert_negative "4.A" "parametros_suprimidos" "Numero incorreto de argumentos" '
func soma(a, b)
    return a + b

func main()
    print soma(10)
'

# [4.B] Exceder parâmetros na chamada
assert_negative "4.B" "parametros_excedidos" "Numero incorreto de argumentos" '
func dobro(a)
    return a * 2

func main()
    print dobro(10, 20, 30)
'

# [4.C] Alterar tipos dos parâmetros (ByVal, ByRef e R-value)
assert_negative "4.C" "alterar_tipo_parametro_byval" "Erro de tipo: esperado IntType" '
func altera(a)
    a = "texto"

func main()
    altera(10)
'

assert_negative "4.C" "alterar_tipo_parametro_byref" "Erro de tipo: esperado IntType" '
func corrompeTipo(&r)
    r = "texto"

func main()
    n = 10
    corrompeTipo(&n)
'

assert_negative "4.C" "referencia_para_expressao_rvalue" "L-value" '
func f(&r)
    r = 1

func main()
    f(&(1 + 2))
'

echo ""
echo "Resumo Final: $passed / $total suites aprovadas."