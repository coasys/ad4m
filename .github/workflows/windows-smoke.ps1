# Smoke the Windows executor that this job just built.
# Init a local-universe data folder, write links, stop that process by its
# pid, start again, read the same links (the perspective store is RocksDB),
# then start a second process on the same folder while the first still runs.
# That second process must exit 79 and say another executor holds the folder.
# Nothing here is stopped by process name.

$ErrorActionPreference = 'Stop'
$PSNativeCommandUseErrorActionPreference = $false
$ProgressPreference = 'SilentlyContinue'

$Admin = 'winb-smoke-admin'
$Pass = 'winb-smoke-pass'
$Data = Join-Path $env:RUNNER_TEMP 'data'
$LogDir = Join-Path $env:RUNNER_TEMP 'winb-smoke'
$Root = (Get-Location).Path
$Executor = Join-Path $Root 'target\release\ad4m-executor.exe'
$Ad4m = Join-Path $Root 'target\release\ad4m.exe'
$SmokeLog = Join-Path $LogDir 'smoke.log'
$Started = New-Object System.Collections.Generic.List[object]

function Log([string]$Message) {
    $line = '{0} {1}' -f (Get-Date -Format 'o'), $Message
    Add-Content -Path $SmokeLog -Value $line -Encoding utf8
    Write-Host $line
}

function Read-Shared([string]$Path) {
    if (-not (Test-Path -LiteralPath $Path)) { return '' }
    $stream = $null
    $reader = $null
    try {
        $stream = [System.IO.File]::Open($Path, 'Open', 'Read', 'ReadWrite')
        $reader = New-Object System.IO.StreamReader($stream)
        return $reader.ReadToEnd()
    } catch {
        return ''
    } finally {
        if ($reader) { $reader.Dispose() } elseif ($stream) { $stream.Dispose() }
    }
}

function Read-Pair([string]$Out, [string]$Err) {
    return ((Read-Shared $Out) + "`n" + (Read-Shared $Err)).Trim()
}

function Refresh-Proc($Ex) {
    try { $Ex.Proc.Refresh() } catch { }
}

function Start-Executor([string]$Name) {
    $out = Join-Path $LogDir "$Name.out.log"
    $err = Join-Path $LogDir "$Name.err.log"
    $proc = Start-Process -FilePath $Executor -WorkingDirectory $Root -WindowStyle Hidden -PassThru `
        -ArgumentList @(
            'run', '--universe', 'local', '--app-data-path', $Data,
            '--port', '0', '--localhost', 'true',
            '--run-holochain', 'false', '--run-dapp-server', 'false',
            '--admin-credential', $Admin
        ) `
        -RedirectStandardOutput $out -RedirectStandardError $err
    $ex = [pscustomobject]@{ Name = $Name; Proc = $proc; Out = $out; Err = $err; Started = Get-Date }
    $Started.Add($ex) | Out-Null
    Log "started $($ex.Name) pid $($proc.Id)"
    return $ex
}

function Wait-Ready($Ex, [int]$Seconds) {
    $deadline = (Get-Date).AddSeconds($Seconds)
    $portFile = Join-Path $Data 'executor-port'
    while ((Get-Date) -lt $deadline) {
        Refresh-Proc $Ex
        if ($Ex.Proc.HasExited) {
            throw "$($Ex.Name) pid $($Ex.Proc.Id) exited $($Ex.Proc.ExitCode) before it was ready:`n$(Read-Pair $Ex.Out $Ex.Err)"
        }
        $port = 0
        $logged = Read-Pair $Ex.Out $Ex.Err
        if ($logged -match 'API server starting on http://(\[[^\]]+\]|[^/\s]+)') {
            $hostPort = $Matches[1]
            $parsed = 0
            if ([int]::TryParse(($hostPort.Split(':')[-1]), [ref]$parsed)) { $port = $parsed }
        }
        if ($port -eq 0 -and (Test-Path -LiteralPath $portFile)) {
            $written = (Get-Item -LiteralPath $portFile).LastWriteTime
            if ($written -gt $Ex.Started.AddSeconds(-2)) {
                $raw = (Read-Shared $portFile).Trim()
                $parsed = 0
                if ([int]::TryParse($raw, [ref]$parsed)) { $port = $parsed }
            }
        }
        if ($port -gt 0) {
            try {
                $response = Invoke-WebRequest -Uri "http://127.0.0.1:$port/health" -UseBasicParsing -TimeoutSec 2
                if ($response.StatusCode -eq 200) {
                    Log "$($Ex.Name) pid $($Ex.Proc.Id) ready on $port"
                    return $port
                }
            } catch { }
        }
        Start-Sleep -Milliseconds 500
    }
    throw "$($Ex.Name) pid $($Ex.Proc.Id) was not ready in ${Seconds}s:`n$(Read-Pair $Ex.Out $Ex.Err)"
}

function Run-Cli([int]$Port, [string[]]$Cmd, [int]$TimeoutSec) {
    $id = [guid]::NewGuid().ToString('n')
    $out = Join-Path $LogDir "cli-$id.out.log"
    $err = Join-Path $LogDir "cli-$id.err.log"
    $proc = Start-Process -FilePath $Ad4m -WorkingDirectory $Root -WindowStyle Hidden -PassThru `
        -ArgumentList (@('--executor-url', "http://127.0.0.1:$Port", '--admin-credential', $Admin) + $Cmd) `
        -RedirectStandardOutput $out -RedirectStandardError $err
    if (-not $proc.WaitForExit($TimeoutSec * 1000)) {
        Stop-Process -Id $proc.Id -Force -ErrorAction SilentlyContinue
        throw "ad4m timed out after ${TimeoutSec}s: $($Cmd -join ' ')"
    }
    $stdout = Read-Shared $out
    $stderr = Read-Shared $err
    Log "--- ad4m $($Cmd -join ' ') exit=$($proc.ExitCode) ---"
    Log ($stdout + "`n" + $stderr).Trim()
    if ($proc.ExitCode -ne 0) { throw "ad4m $($Cmd -join ' ') failed ($($proc.ExitCode))" }
    return [pscustomobject]@{ Out = $stdout; Err = $stderr; Text = ($stdout + "`n" + $stderr) }
}

function Stop-ByPid($Ex, [int]$Port) {
    Refresh-Proc $Ex
    $id = $Ex.Proc.Id
    if ($Ex.Proc.HasExited) {
        Log "pid $id already exited $($Ex.Proc.ExitCode)"
        return
    }
    Log "stopping pid $id"
    if ($Port -gt 0) {
        try {
            Run-Cli $Port @('runtime', 'quit') 90 | Out-Null
        } catch {
            Log "runtime quit for pid ${id}: $($_.Exception.Message)"
        }
    }
    Refresh-Proc $Ex
    if (-not $Ex.Proc.HasExited) {
        if (-not $Ex.Proc.WaitForExit(30000)) {
            Stop-Process -Id $id -Force
            if (-not $Ex.Proc.WaitForExit(20000)) { throw "pid $id did not exit" }
            Log "pid $id ended by Stop-Process -Id"
        }
    }
    Refresh-Proc $Ex
    Log "pid $id exit $($Ex.Proc.ExitCode)"
}

function Assert-Links([string]$Text) {
    foreach ($needle in @('winb://smoke/one', 'winb://smoke/two')) {
        if ($Text -notlike "*$needle*") { throw "missing $needle in:`n$Text" }
    }
}

New-Item -ItemType Directory -Force -Path $LogDir | Out-Null
Set-Content -Path $SmokeLog -Value '' -Encoding utf8

Get-ChildItem Env: | Where-Object { $_.Name -like 'AD4M_*' } | ForEach-Object {
    Remove-Item -Path "Env:$($_.Name)"
}
$env:RUST_LOG = 'info'

if (-not (Test-Path -LiteralPath $Executor)) { throw "missing $Executor" }
if (-not (Test-Path -LiteralPath $Ad4m)) { throw "missing $Ad4m" }

try {
    Log "executor $Executor"
    Log "data $Data"

    $init = Start-Process -FilePath $Executor -WorkingDirectory $Root -WindowStyle Hidden -PassThru -Wait `
        -ArgumentList @('init', '--data-path', $Data, '--universe', 'local') `
        -RedirectStandardOutput (Join-Path $LogDir 'init.out.log') `
        -RedirectStandardError (Join-Path $LogDir 'init.err.log')
    $initText = Read-Pair (Join-Path $LogDir 'init.out.log') (Join-Path $LogDir 'init.err.log')
    Log "init exit $($init.ExitCode)"
    Log $initText
    if ($init.ExitCode -ne 0) { throw "init failed ($($init.ExitCode))" }

    $first = Start-Executor 'executor-a'
    $port = Wait-Ready $first 240
    $generated = Run-Cli $port @('agent', 'generate', '--passphrase', $Pass) 300
    if ($generated.Text -notmatch 'Agent generated') {
        throw "agent generate did not say it generated:`n$($generated.Text)"
    }

    $added = Run-Cli $port @('perspectives', 'add', 'winb-smoke') 120
    $uuids = [regex]::Matches($added.Out, '[0-9a-fA-F]{8}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{12}')
    if ($uuids.Count -lt 1) { throw "perspectives add printed no uuid:`n$($added.Out)" }
    $uuid = $uuids[$uuids.Count - 1].Value
    Log "perspective $uuid"

    Run-Cli $port @('perspectives', 'add-link', $uuid, 'winb://smoke/a', 'winb://smoke/one', 'winb://says') 120 | Out-Null
    Run-Cli $port @('perspectives', 'add-link', $uuid, 'winb://smoke/b', 'winb://smoke/two', 'winb://says') 120 | Out-Null
    Assert-Links (Run-Cli $port @('perspectives', 'query-links', $uuid) 120).Text

    $rocks = @(Get-ChildItem -Path (Join-Path $Data 'perspectives') -Recurse -Filter 'CURRENT' -File -ErrorAction SilentlyContinue)
    if ($rocks.Count -lt 1) { throw "no RocksDB CURRENT file under $Data\perspectives" }
    Log ("rocksdb " + (($rocks | ForEach-Object { $_.FullName }) -join ', '))

    Stop-ByPid $first $port
    Refresh-Proc $first
    if (-not $first.Proc.HasExited) { throw "pid $($first.Proc.Id) still running after stop" }

    $second = Start-Executor 'executor-b'
    $port = Wait-Ready $second 240
    $status = Run-Cli $port @('agent', 'status') 120
    if ($status.Text -notmatch 'is_unlocked:\s*.*true') {
        Run-Cli $port @('agent', 'unlock', '--passphrase', $Pass, '--holochain', 'false') 180 | Out-Null
    }
    Assert-Links (Run-Cli $port @('perspectives', 'query-links', $uuid) 120).Text
    Log "links still there after restart, perspective $uuid"

    $clash = Start-Executor 'executor-lock'
    if (-not $clash.Proc.WaitForExit(60000)) {
        throw "second open pid $($clash.Proc.Id) did not exit:`n$(Read-Pair $clash.Out $clash.Err)"
    }
    Refresh-Proc $clash
    $clashText = Read-Pair $clash.Out $clash.Err
    Log "locked-store pid $($clash.Proc.Id) exit $($clash.Proc.ExitCode)"
    Log $clashText
    if ($clash.Proc.ExitCode -ne 79) { throw "locked store exited $($clash.Proc.ExitCode), expected 79" }
    if ($clashText -notmatch 'another executor') { throw "locked store did not say another executor" }
    if ($clashText -notmatch 'Refusing to start') { throw "locked store did not say Refusing to start" }

    Refresh-Proc $second
    if ($second.Proc.HasExited) { throw "the running executor exited when the locked open failed" }
    $health = Invoke-WebRequest -Uri "http://127.0.0.1:$port/health" -UseBasicParsing -TimeoutSec 5
    if ($health.StatusCode -ne 200) { throw "health after the locked open was $($health.StatusCode)" }
    Log "pid $($second.Proc.Id) still serving on $port after the locked open"

    Stop-ByPid $second $port
    Log 'SMOKE PASS'
} finally {
    foreach ($ex in $Started) {
        Refresh-Proc $ex
        if (-not $ex.Proc.HasExited) {
            Log "cleanup Stop-Process -Id $($ex.Proc.Id) ($($ex.Name))"
            Stop-Process -Id $ex.Proc.Id -Force -ErrorAction SilentlyContinue
            try { $ex.Proc.WaitForExit(15000) | Out-Null } catch { }
        }
    }
}
