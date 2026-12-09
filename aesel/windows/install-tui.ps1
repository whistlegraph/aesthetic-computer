# Install the Node-based Aesel TUI in the current Windows user's profile.
#
#   irm https://aesel.app | iex
#
# aesel.app answers PowerShell with this script (a browser and curl get the
# page); it is also https://aesel.app/install.ps1.
#
# Each step it reaches goes to aesthetic.computer/api/aesel-install, so an
# install that fails is one we can see and fix: the step, whether it worked,
# the error if not, seconds so far, Windows, the processor, the PowerShell and
# Node versions and whether `a` was free, under a random id for this one run.
# No account, host or user name goes with it; your profile folder is written
# as ~. Kept 35 days. $env:AESEL_NO_REPORT=1 or $env:DO_NOT_TRACK=1 sends
# nothing.
[CmdletBinding()]
param([string]$InstallRoot = (Join-Path $env:LOCALAPPDATA 'Aesthetic Computer\AeselTUI'))

# `irm … | iex` runs this in the caller's own session, so the work happens in a
# child scope: the session keeps its own ErrorActionPreference and gains only
# the new PATH.
& {
$ErrorActionPreference = 'Stop'

$clock = [Diagnostics.Stopwatch]::StartNew()
$run = -join (1..16 | ForEach-Object { '{0:x}' -f (Get-Random -Maximum 16) })
$quiet = ($env:AESEL_NO_REPORT -and $env:AESEL_NO_REPORT -ne '0') -or ($env:DO_NOT_TRACK -and $env:DO_NOT_TRACK -ne '0')
$edition = if ($PSVersionTable.PSEdition -eq 'Core') { 'pwsh' } else { 'powershell' }
$facts = @{
    os = 'Windows'; arch = "$env:PROCESSOR_ARCHITECTURE"
    shell = "$edition $($PSVersionTable.PSVersion.Major).$($PSVersionTable.PSVersion.Minor)"
    via = if ($PSCommandPath) { 'script' } else { 'irm' }
    node = ''; shortcut = ''; version = ''
}
function Plain([string]$text) {
    if ($env:USERPROFILE) { $text = $text.Replace($env:USERPROFILE, '~') }
    $text = $text -replace '[^\x20-\x7e]', ''
    $text.Substring(0, [Math]::Min(200, $text.Length))
}
# Never slows the install by more than a moment, and never fails it.
function Report([string]$step, [bool]$ok = $true, [string]$detail = '') {
    if ($quiet) { return }
    $body = @{ run = $run; step = $step; ok = $ok; detail = (Plain $detail); at = [int]$clock.ElapsedMilliseconds } + $facts
    try {
        Invoke-RestMethod -Method Post -Uri 'https://aesthetic.computer/api/aesel-install' -ContentType 'application/json' `
            -Body ($body | ConvertTo-Json -Compress) -TimeoutSec 3 | Out-Null
    } catch {}
}

if (-not $quiet) { Write-Output 'Reporting each step to aesthetic.computer, to catch failed installs ($env:AESEL_NO_REPORT=1 to skip).' }
try {
    Report start
    $node = (Get-Command node.exe -CommandType Application -ErrorAction SilentlyContinue | Select-Object -First 1).Source
    if (-not $node) { throw 'Aesel needs Node.js 22 or newer: install it from https://nodejs.org, then run this again.' }
    $tar = (Get-Command tar.exe -CommandType Application -ErrorAction SilentlyContinue | Select-Object -First 1).Source
    if (-not $tar) { throw 'Aesel needs tar.exe, which Windows 10 (1803) and later include.' }
    $nodeVersion = & $node --version
    $facts.node = "path $nodeVersion"
    $major = $nodeVersion.TrimStart('v').Split('.')[0]
    if ($LASTEXITCODE -ne 0 -or [int]$major -lt 22) { throw "Aesel needs Node.js 22 or newer (this is $nodeVersion): install it from https://nodejs.org, then run this again." }
    Report node

    $release = Invoke-RestMethod 'https://aesthetic.computer/aesel.json'
    if ($release.version -notmatch '^\d+\.\d+\.\d+([.-][a-zA-Z0-9.-]+)?$' -or $release.sha256 -notmatch '^[0-9a-f]{64}$') {
        throw 'Invalid Aesel release manifest.'
    }
    $tag = "$($release.version)-$($release.sha256.Substring(0,12))"
    $releases = Join-Path $InstallRoot 'releases'
    $bin = Join-Path $InstallRoot 'bin'
    New-Item -ItemType Directory -Force -Path $releases,$bin | Out-Null
    $versionDir = Join-Path $releases $tag
    $stage = Join-Path $releases ([guid]::NewGuid().ToString())
    New-Item -ItemType Directory -Path $stage | Out-Null
    try {
        if (-not (Test-Path -LiteralPath $versionDir)) {
            $archive = Join-Path $stage 'release.tar.gz'
            # Windows PowerShell draws its progress bar so slowly that it
            # stretches a download many times over.
            $ProgressPreference = 'SilentlyContinue'
            Invoke-WebRequest -UseBasicParsing 'https://aesthetic.computer/aesel.tar.gz' -OutFile $archive
            if ((Get-FileHash -LiteralPath $archive -Algorithm SHA256).Hash -ne $release.sha256) { throw 'Release checksum mismatch.' }
            Report download
            $app = Join-Path $stage 'app'
            New-Item -ItemType Directory -Path $app | Out-Null
            & $tar -xzf $archive -C $app
            if ($LASTEXITCODE -ne 0) { throw 'Could not unpack Aesel.' }
            $version = & $node (Join-Path $app 'src\terminal-cli.mjs') --version
            if ($LASTEXITCODE -ne 0 -or $version -ne "aesel $($release.version)") { throw 'The unpacked TUI failed its version check.' }
            try { [IO.Directory]::Move($app,$versionDir) }
            catch { if (-not [IO.Directory]::Exists($versionDir)) { throw } }
            Report unpack
        } else {
            Report download $true 'already here'
        }
        $facts.version = $release.version
        $launcher = "@echo off`r`nsetlocal`r`nif not defined BROWSER set `"BROWSER=explorer.exe`"`r`nnode.exe `"%~dp0..\releases\$tag\src\terminal-cli.mjs`" %*`r`n"
        # `aesel` is the command. `a` is a shortcut, written only when it is already
        # Aesel's or nothing else on this machine answers to `a`.
        $short = Join-Path $bin 'a.cmd'
        $holder = $null
        if ([IO.File]::Exists($short)) { $facts.shortcut = 'kept' }
        else {
            $holder = Get-Command a -ErrorAction SilentlyContinue | Select-Object -First 1
            $facts.shortcut = if ($holder) { 'taken' } else { 'free' }
        }
        $names = @('aesel')
        if (-not $holder) { $names += 'a' }
        foreach ($name in $names) {
            $cmd = Join-Path $bin "$name.cmd"
            $temp = Join-Path $stage "$name.cmd"
            [IO.File]::WriteAllText($temp,$launcher,[Text.Encoding]::ASCII)
            if ([IO.File]::Exists($cmd)) { [IO.File]::Replace($temp,$cmd,(Join-Path $stage "previous-$name.cmd")) }
            else { [IO.File]::Move($temp,$cmd) }
        }
        $userPath = [Environment]::GetEnvironmentVariable('Path','User')
        $newPath = (@($bin) + @($userPath -split ';' | Where-Object { $_ -and $_ -ne $bin })) -join ';'
        if ($userPath -ne $newPath) { [Environment]::SetEnvironmentVariable('Path',$newPath,'User') }
        $env:Path = (@($bin) + @($env:Path -split ';' | Where-Object { $_ -and $_ -ne $bin })) -join ';'
        Report links
        Write-Output "Aesel TUI $($release.version) is installed. Type aesel to open it."
        if ($holder) {
            $where = if ($holder.Source) { $holder.Source } else { $holder.Name }
            Write-Output "a is already taken here ($where), so Aesel left it alone."
        } else { Write-Output 'a is a shortcut for it.' }
    } finally {
        if (Test-Path -LiteralPath $stage) { Remove-Item -LiteralPath $stage -Recurse -Force }
    }
    Report done
} catch {
    Report fail $false $_.Exception.Message
    throw
}
}
