param(
    [string]$HostName = 'localhost',
    [int]$Port = 4005,
    [int]$StartupTimeoutSeconds = 15,
    [int]$ClientTimeoutSeconds = 30
)

$ErrorActionPreference = 'Stop'

function Wait-ForTcpPort {
    param(
        [string]$HostName,
        [int]$Port,
        [int]$TimeoutSeconds
    )

    $deadline = (Get-Date).AddSeconds($TimeoutSeconds)

    while ((Get-Date) -lt $deadline) {
        try {
            $client = [System.Net.Sockets.TcpClient]::new()
            try {
                $async = $client.BeginConnect($HostName, $Port, $null, $null)
                if ($async.AsyncWaitHandle.WaitOne(500) -and $client.Connected) {
                    $client.EndConnect($async) | Out-Null
                    return
                }
            }
            finally {
                $client.Dispose()
            }
        }
        catch {
        }

        Start-Sleep -Milliseconds 250
    }

    throw "Timed out waiting for $HostName`:$Port to accept connections."
}

function Stop-ProcessTree {
    param([System.Diagnostics.Process]$Process)

    if ($null -ne $Process -and -not $Process.HasExited) {
        $children = Get-CimInstance Win32_Process -Filter "ParentProcessId = $($Process.Id)" -ErrorAction SilentlyContinue
        foreach ($child in $children) {
            $childProcess = Get-Process -Id $child.ProcessId -ErrorAction SilentlyContinue
            if ($null -ne $childProcess) {
                Stop-ProcessTree -Process $childProcess
            }
        }
        Stop-Process -Id $Process.Id -Force -ErrorAction SilentlyContinue
    }
}

$repoRoot = Split-Path -Parent $PSScriptRoot
$devProcess = $null
$clientProcess = $null
$devStdoutPath = $null
$devStderrPath = $null
$stdoutPath = $null
$stderrPath = $null

try {
    $listener = Get-NetTCPConnection -LocalPort $Port -ErrorAction SilentlyContinue |
        Where-Object { $_.State -eq 'Listen' }
    if ($listener) {
        throw "Port $Port is already in use. Stop the existing listener before running the smoke test."
    }

    $devCommand = '. .\tools\qlot.ps1; qlot exec sbcl --load dev.lisp'
    $devStdoutPath = [System.IO.Path]::GetTempFileName()
    $devStderrPath = [System.IO.Path]::GetTempFileName()
    $devProcess = Start-Process powershell `
        -ArgumentList '-NoProfile', '-ExecutionPolicy', 'Bypass', '-Command', $devCommand `
        -WorkingDirectory $repoRoot `
        -PassThru `
        -WindowStyle Hidden `
        -RedirectStandardOutput $devStdoutPath `
        -RedirectStandardError $devStderrPath

    Wait-ForTcpPort -HostName $HostName -Port $Port -TimeoutSeconds $StartupTimeoutSeconds

    $env:spectacl_SMOKETEST_HOST = $HostName
    $env:spectacl_SMOKETEST_PORT = [string]$Port

    $clientCommand = ". .\tools\qlot.ps1; qlot exec sbcl --script tools\smoketest-client.lisp"
    $stdoutPath = [System.IO.Path]::GetTempFileName()
    $stderrPath = [System.IO.Path]::GetTempFileName()
    $clientProcess = Start-Process powershell `
        -ArgumentList '-NoProfile', '-ExecutionPolicy', 'Bypass', '-Command', $clientCommand `
        -WorkingDirectory $repoRoot `
        -PassThru `
        -WindowStyle Hidden `
        -RedirectStandardOutput $stdoutPath `
        -RedirectStandardError $stderrPath

    if (-not $clientProcess.WaitForExit($ClientTimeoutSeconds * 1000)) {
        throw "Timed out waiting for the smoke-test client to finish."
    }

    $clientProcess.Refresh()
    $clientExitCode = if ($null -eq $clientProcess.ExitCode) { 0 } else { $clientProcess.ExitCode }
    $stdout = Get-Content -LiteralPath $stdoutPath -Raw
    $stderr = Get-Content -LiteralPath $stderrPath -Raw

    if ($stdout) {
        Write-Host $stdout.TrimEnd()
    }

    if ($clientExitCode -ne 0) {
        if ($stderr) {
            Write-Error $stderr.TrimEnd()
        }
        throw "Smoke-test client exited with code $clientExitCode."
    }

    Write-Host "Smoke test passed against $HostName`:$Port."
}
catch {
    $clientStdout = if ($stdoutPath -and (Test-Path $stdoutPath)) { Get-Content -LiteralPath $stdoutPath -Raw } else { '' }
    $clientStderr = if ($stderrPath -and (Test-Path $stderrPath)) { Get-Content -LiteralPath $stderrPath -Raw } else { '' }
    $devStdout = if ($devStdoutPath -and (Test-Path $devStdoutPath)) { Get-Content -LiteralPath $devStdoutPath -Raw } else { '' }
    $devStderr = if ($devStderrPath -and (Test-Path $devStderrPath)) { Get-Content -LiteralPath $devStderrPath -Raw } else { '' }

    if ($clientStdout) {
        Write-Host "Client stdout:"
        Write-Host $clientStdout.TrimEnd()
    }

    if ($clientStderr) {
        Write-Host "Client stderr:"
        Write-Host $clientStderr.TrimEnd()
    }

    if ($devStdout) {
        Write-Host "Dev stdout:"
        Write-Host $devStdout.TrimEnd()
    }

    if ($devStderr) {
        Write-Host "Dev stderr:"
        Write-Host $devStderr.TrimEnd()
    }

    Write-Error $_
    exit 1
}
finally {
    Remove-Item Env:\spectacl_SMOKETEST_HOST -ErrorAction SilentlyContinue
    Remove-Item Env:\spectacl_SMOKETEST_PORT -ErrorAction SilentlyContinue

    if ($null -ne $clientProcess) {
        Stop-ProcessTree -Process $clientProcess
    }

    if ($stdoutPath) {
        Remove-Item -LiteralPath $stdoutPath -ErrorAction SilentlyContinue
    }

    if ($stderrPath) {
        Remove-Item -LiteralPath $stderrPath -ErrorAction SilentlyContinue
    }

    if ($devStdoutPath) {
        Remove-Item -LiteralPath $devStdoutPath -ErrorAction SilentlyContinue
    }

    if ($devStderrPath) {
        Remove-Item -LiteralPath $devStderrPath -ErrorAction SilentlyContinue
    }

    Stop-ProcessTree -Process $devProcess
}
