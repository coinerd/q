# q installer for Windows — sets up Racket + q dependencies
# Usage: Invoke-Expression (Invoke-WebRequest -Uri https://raw.githubusercontent.com/coinerd/q/main/scripts/install.ps1).Content
# Or download and run: .\install.ps1

param(
    [string]$QDir = "$env:USERPROFILE\.q",
    [string]$RacketVersion = "9.3",
    [string]$InstallerSha256 = ""
)

$ErrorActionPreference = "Stop"

Write-Host "=== q installer (Windows) ===" -ForegroundColor Cyan

# Check for Racket
$racket = Get-Command racket -ErrorAction SilentlyContinue
if ($racket) {
    $v = & racket --version 2>$null
    Write-Host "✓ Racket $v found"
} else {
    Write-Host "Installing Racket ${RacketVersion}..."

    $procArch = $env:PROCESSOR_ARCHITECTURE
    if ($procArch -eq "ARM64") {
        $arch = "arm64"
        $expected = "15cd4ace652427465c7c576bad4aede2b8519cb6b59b190c9a22862cf57e7924"
    } elseif ($procArch -eq "AMD64" -or $procArch -eq "x86_64") {
        $arch = "x86_64"
        $expected = "5bea9560f8bc6c9d31d55b52a2f83fb5947e57cf625e1865e6091a428c13fe60"
    } else {
        Write-Error "Unsupported Windows architecture: $procArch"
        exit 1
    }

    # An explicit published hash may override the reviewed table; an
    # unverified installer is never executed.
    if ($InstallerSha256 -ne "") {
        $expected = $InstallerSha256.ToLowerInvariant()
    }
    if ($RacketVersion -ne "9.3" -and $InstallerSha256 -eq "") {
        Write-Error "No reviewed SHA-256 for Racket ${RacketVersion}/${arch}. Set -InstallerSha256 to the published value."
        exit 1
    }

    $url = "https://download.racket-lang.org/installers/${RacketVersion}/racket-${RacketVersion}-${arch}-win32-cs.exe"
    $out = Join-Path $env:TEMP "racket-${RacketVersion}-${arch}-install.exe"
    Invoke-WebRequest -Uri $url -OutFile $out
    $actual = (Get-FileHash -Algorithm SHA256 -Path $out).Hash.ToLowerInvariant()
    if ($actual -ne $expected) {
        Write-Error "Installer checksum mismatch for $url`nexpected: $expected`nactual:   $actual"
        Remove-Item $out -ErrorAction SilentlyContinue
        exit 1
    }

    Start-Process -FilePath $out -ArgumentList "/S" -Wait
    Remove-Item $out -ErrorAction SilentlyContinue

    # Refresh PATH for this session
    $env:Path = [System.Environment]::GetEnvironmentVariable("Path", "Machine") + ";" + [System.Environment]::GetEnvironmentVariable("Path", "User")
    $racket = Get-Command racket -ErrorAction SilentlyContinue
    if (-not $racket) {
        Write-Error "Racket installation failed. Please install manually: https://racket-lang.org/install/"
        exit 1
    }
}

# Install q
Write-Host "Installing q..."
if (Test-Path $QDir) {
    Write-Host "Updating existing q installation at $QDir"
    Push-Location $QDir
    git pull
} else {
    git clone https://github.com/coinerd/q.git $QDir
    Push-Location $QDir
}

# Install dependencies
& raco pkg install --auto --batch 2>&1 | Write-Host

Pop-Location

# PATH guidance
Write-Host ""
Write-Host "=== q installed successfully ===" -ForegroundColor Green
Write-Host "Add to your PATH:"
Write-Host "  [Environment]::SetEnvironmentVariable('Path', \`$env:Path + ';$QDir', 'User')"
Write-Host ""
Write-Host "Then run: q --version"
Write-Host ""
Write-Host "NOTE: On Windows, store credentials via environment variables:"
Write-Host "  [Environment]::SetEnvironmentVariable('Q_OPENAI_API_KEY', 'sk-...', 'User')"
Write-Host "Or use the Windows Credential Manager backend (available since v0.70.2)."
