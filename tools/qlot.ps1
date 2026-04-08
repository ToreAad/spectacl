function Invoke-QlotSbcl {
    param(
        [Parameter(Mandatory)]
        [string[]]$EvalForms,

        [string]$QuicklispSetup = (Join-Path $HOME 'quicklisp\setup.lisp')
    )

    $tempFile = Join-Path ([System.IO.Path]::GetTempPath()) ("qlot-" + [System.Guid]::NewGuid().ToString() + ".lisp")
    $scriptLines = @(
        '(load "' + $QuicklispSetup.Replace('\', '/') + '")'
        '(ql:quickload :qlot)'
    ) + $EvalForms

    try {
        Set-Content -LiteralPath $tempFile -Value ($scriptLines -join [Environment]::NewLine) -Encoding ascii

        & sbcl `
            --no-userinit `
            --no-sysinit `
            --load $tempFile `
            --quit
    }
    finally {
        if (Test-Path $tempFile) {
            Remove-Item -LiteralPath $tempFile -Force
        }
    }
}

function qlot {
    param(
        [Parameter(Position = 0)]
        [string]$Command,

        [Parameter(ValueFromRemainingArguments = $true)]
        [string[]]$Args
    )

    switch ($Command) {
        'init' {
            Invoke-QlotSbcl -EvalForms @(
                '(setf *default-pathname-defaults* (truename "."))'
                '(qlot:init *default-pathname-defaults*)'
            )
        }

        'install' {
            Invoke-QlotSbcl -EvalForms @(
                '(setf *default-pathname-defaults* (truename "."))'
                '(setf qlot:*project-root* *default-pathname-defaults*)'
                '(qlot:install)'
            )
        }

        'exec' {
            if (-not $Args) {
                Write-Host 'Usage: qlot exec <command> [args...]'
                return
            }

            qlot install | Out-Null

            $exe = $Args[0]
            $rest = @()
            if ($Args.Count -gt 1) {
                $rest = $Args[1..($Args.Count - 1)]
            }

            if ($exe -eq 'sbcl') {
                $setup = Join-Path (Get-Location) '.qlot\setup.lisp'

                & sbcl `
                    --no-userinit `
                    --no-sysinit `
                    --load $setup `
                    @rest
            }
            else {
                & $exe @rest
            }
        }

        default {
            Write-Host 'qlot commands: init install exec'
        }
    }
}
