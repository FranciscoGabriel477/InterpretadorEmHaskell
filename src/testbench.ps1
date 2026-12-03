$ErrorActionPreference = "Continue"

$ScriptDir = $PSScriptRoot
$Exe = Join-Path $ScriptDir "interpretador.exe"
$TestSuite = Join-Path $ScriptDir "testbench.txt"
$Utf8NoBom = New-Object System.Text.UTF8Encoding($false)

if (-not (Test-Path $TestSuite)) {
    Write-Error "Arquivo '$TestSuite' nao encontrado."
    exit 1
}

$needsBuild = $false
if (-not (Test-Path $Exe)) {
    $needsBuild = $true
} else {
    $exeTime = (Get-Item $Exe).LastWriteTime
    $sources = @(
        (Join-Path $ScriptDir "Scanner.x"),
        (Join-Path $ScriptDir "ParserToken.hs"),
        (Join-Path $ScriptDir "State.hs"),
        (Join-Path $ScriptDir "Parser.hs")
    )
    foreach ($src in $sources) {
        if ((Test-Path $src) -and ((Get-Item $src).LastWriteTime -gt $exeTime)) {
            $needsBuild = $true
            break
        }
    }
}

if ($needsBuild) {
    Write-Host "Compilando interpretador em $ScriptDir..."
    Push-Location $ScriptDir
    try {
        & alex Scanner.x
        if ($LASTEXITCODE -ne 0) {
            Write-Error "Falha na execucao do Alex."
            exit 1
        }
        & ghc -O2 Parser.hs Scanner.hs ParserToken.hs State.hs -o interpretador.exe
        if ($LASTEXITCODE -ne 0) {
            Write-Error "Falha na compilacao com GHC."
            exit 1
        }
    } finally {
        Pop-Location
    }
}

Write-Host "Executando suites de teste..."

$total = 0
$passed = 0

function Invoke-Interpreter {
    param(
        [string]$SourceFile,
        [string[]]$StdinLines = @(),
        [int]$TimeoutMs = 10000
    )

    $psi = New-Object System.Diagnostics.ProcessStartInfo
    $psi.FileName = $Exe
    $psi.Arguments = "`"$SourceFile`""
    $psi.WorkingDirectory = $ScriptDir
    $psi.UseShellExecute = $false
    $psi.CreateNoWindow = $true
    $psi.RedirectStandardInput = $true
    $psi.RedirectStandardOutput = $true
    $psi.RedirectStandardError = $true

    $proc = New-Object System.Diagnostics.Process
    $proc.StartInfo = $psi

    try {
        [void]$proc.Start()

        $stdoutTask = $proc.StandardOutput.ReadToEndAsync()
        $stderrTask = $proc.StandardError.ReadToEndAsync()

        $stdinWriter = New-Object System.IO.StreamWriter($proc.StandardInput.BaseStream, $Utf8NoBom)
        foreach ($line in $StdinLines) {
            $stdinWriter.WriteLine($line)
        }
        $stdinWriter.Flush()
        $stdinWriter.Close()

        if (-not $proc.WaitForExit($TimeoutMs)) {
            try { $proc.Kill() } catch {}
            return "[TIMEOUT] Execucao excedeu ${TimeoutMs}ms"
        }

        [void]$stdoutTask.Wait(1000)
        [void]$stderrTask.Wait(1000)
        return ($stdoutTask.Result + "`n" + $stderrTask.Result)
    } finally {
        $proc.Dispose()
    }
}

function Assert-Positive {
    param(
        [string]$Item,
        [string]$Name,
        [string]$File,
        [string[]]$StdinLines,
        [string]$Expected
    )
    $script:total++

    $output = Invoke-Interpreter -SourceFile $File -StdinLines $StdinLines
    if (($output -match [regex]::Escape($Expected)) -and ($output -notmatch "FAIL:") -and ($output -notmatch "\[TIMEOUT\]")) {
        Write-Host "[PASS] [$Item] $Name" -ForegroundColor Green
        $script:passed++
    } else {
        Write-Host "[FAIL] [$Item] $Name" -ForegroundColor Red
        Write-Host $output
    }
}

function Assert-Negative {
    param(
        [string]$Item,
        [string]$Name,
        [string]$Pattern,
        [string]$Code
    )
    $script:total++

    $tmpFile = Join-Path ([System.IO.Path]::GetTempPath()) ("{0}_{1}.txt" -f $Name, [System.Guid]::NewGuid().ToString("N"))
    [System.IO.File]::WriteAllText($tmpFile, $Code + "`n", $Utf8NoBom)

    try {
        $output = Invoke-Interpreter -SourceFile $tmpFile
    } finally {
        Remove-Item $tmpFile -Force -ErrorAction SilentlyContinue
    }

    if (($output -match $Pattern) -and ($output -notmatch "\[TIMEOUT\]")) {
        Write-Host "[PASS] [$Item] $Name" -ForegroundColor Green
        $script:passed++
    } else {
        Write-Host "[FAIL] [$Item] $Name (esperado padrao: '$Pattern')" -ForegroundColor Red
        Write-Host $output
    }
}

# Suite positiva completa (2.C, 2.D, 3.A, 4.D, condicionais, lacos, listas, E/S)
Assert-Positive `
    -Item "2.C/2.D/3.A/4.D" `
    -Name "suite_completa_funcionalidades" `
    -File $TestSuite `
    -StdinLines @("42", "3.14", "True", "'Z'", "Natal") `
    -Expected "ALL_TESTS_PASSED"

# [1.A] Deteccao de erros lexicos
Assert-Negative "1.A" "erro_lexico_caractere_invalido" "lexical error" @'
func main()
    x = 10 @ 2
'@

# [1.B] Deteccao de erros sintaticos
Assert-Negative "1.B" "erro_sintatico_if_sem_then" "Parsing error" @'
func main()
    if 1 < 2
        print 1
    endif
'@

Assert-Negative "1.B" "erro_sintatico_return_fora_de_funcao" "fora de um subprograma" @'
return 10
'@

# [2.A] Variaveis omitidas - detectar erros
Assert-Negative "2.A" "variavel_omitida_nao_declarada" "Variavel nao declarada" @'
func main()
    print variavelInexistente
'@

# [2.B] Entidades duplicadas no mesmo escopo
Assert-Negative "2.B" "parametro_duplicado_mesmo_escopo" "declarado em duplicidade" @'
func soma(a, a)
    return a + a

func main()
    print soma(1, 2)
'@

Assert-Negative "2.B" "subprograma_duplicado_mesmo_escopo" "ja declarado" @'
func f()
    print 1

func f()
    print 2
'@

# [3.B] Misturar tipos incompativeis e detectar erros
Assert-Negative "3.B" "tipos_incompativeis_aritmetica" "Operacao '\+' invalida" @'
func main()
    x = 10 + "texto"
'@

Assert-Negative "3.B" "tipos_incompativeis_relacional" "Operacao relacional '<' invalida" @'
func main()
    if 10 < "texto" then
        print 1
    endif
'@

Assert-Negative "3.B" "tipos_incompativeis_logica" "Operacao 'and' requer operandos booleanos" @'
func main()
    if 1 and true then
        print 1
    endif
'@

Assert-Negative "3.B" "tipos_incompativeis_menos_unario" "Operador unario '-' invalido" @'
func main()
    x = -"texto"
'@

Assert-Negative "3.B" "tipos_incompativeis_reatribuicao" "Erro de tipo: esperado IntType" @'
func main()
    x = 10
    x = "texto"
'@

Assert-Negative "3.B" "tipos_incompativeis_narrowing_float_para_int" "Erro de tipo: esperado IntType" @'
func main()
    x = 10
    x = 3.5
'@

Assert-Negative "3.B" "coercao_explicita_invalida" "Coercao invalida" @'
func main()
    x = int("nao_numero")
'@

Assert-Negative "3.B" "indice_lista_fora_da_faixa" "Indice fora dos limites" @'
func main()
    v = [10, 20]
    print v[5]
'@

# [4.A] Suprimir parametros na chamada
Assert-Negative "4.A" "parametros_suprimidos" "Numero incorreto de argumentos" @'
func soma(a, b)
    return a + b

func main()
    print soma(10)
'@

# [4.B] Exceder parametros na chamada
Assert-Negative "4.B" "parametros_excedidos" "Numero incorreto de argumentos" @'
func dobro(a)
    return a * 2

func main()
    print dobro(10, 20, 30)
'@

# [4.C] Alterar tipos dos parametros (ByVal, ByRef e R-value)
Assert-Negative "4.C" "alterar_tipo_parametro_byval" "Erro de tipo: esperado IntType" @'
func altera(a)
    a = "texto"

func main()
    altera(10)
'@

Assert-Negative "4.C" "alterar_tipo_parametro_byref" "Erro de tipo: esperado IntType" @'
func corrompeTipo(&r)
    r = "texto"

func main()
    n = 10
    corrompeTipo(&n)
'@

Assert-Negative "4.C" "referencia_para_expressao_rvalue" "L-value" @'
func f(&r)
    r = 1

func main()
    f(&(1 + 2))
'@

Write-Host ""
Write-Host "Resumo Final: $passed / $total suites aprovadas." -ForegroundColor Cyan