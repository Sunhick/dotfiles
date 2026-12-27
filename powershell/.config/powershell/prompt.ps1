# PowerShell Prompt Configuration
# Mirrors bash prompt: [AWS_PROFILE] φ dirname ❯

#region Colors — the terminal's own 16, as in bash/colors
$Colors = @{
    BoldRed    = "`e[31m"
    BoldGreen  = "`e[32m"
    BoldBlue   = "`e[34m"
    BoldCyan   = "`e[36m"
    BoldWhite  = "`e[37m"
    BoldOrange = "`e[93m"
    Reset      = "`e[0m"
}
#endregion

function prompt {
    $lastSuccess = $?
    $exitCode = $LASTEXITCODE
    if ($lastSuccess) { $exitCode = 0 }

    $currentDir = Split-Path -Leaf (Get-Location)
    $userName = $env:USERNAME

    $p = ""

    # Terminal title: user:dirname (OSC 0). Emitted as part of the returned
    # prompt string with a BEL terminator; writing it via Write-Host inside the
    # prompt function throws off PSReadLine's render math and smears long lines.
    $p += "`e]0;${userName}:${currentDir}`a"

    # AWS profile
    if ($env:AWS_PROFILE) {
        $p += "$($Colors.BoldOrange)[$($env:AWS_PROFILE)]$($Colors.Reset) "
    }

    # Status indicator
    if ($exitCode -and $exitCode -ne 0) {
        $p += "$($Colors.BoldRed)φ$($Colors.Reset) "
    } else {
        $p += "$($Colors.BoldGreen)φ$($Colors.Reset) "
    }

    # Current directory
    $p += "$($Colors.BoldCyan)$currentDir$($Colors.Reset)"

    # Trailing prompt char (always white, like bash)
    $p += " $($Colors.BoldWhite)❯$($Colors.Reset) "

    return $p
}
