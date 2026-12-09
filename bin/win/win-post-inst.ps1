#Requires -Version 5.1
#Requires -RunAsAdministrator

<#
  Personal Windows 10/11 baseline; every section is a module.

    .\win-post-inst.ps1                 list modules, run the picked ones
    .\win-post-inst.ps1 folders debloat run only those modules
    .\win-post-inst.ps1 app             run a whole category
    .\win-post-inst.ps1 all -DryRun     preview every change
    .\win-post-inst.ps1 all             run every applicable module except miscellaneous, no list
    .\win-post-inst.ps1 folders -Root E:\data

  Set-ExecutionPolicy -ExecutionPolicy RemoteSigned -Scope CurrentUser

#>

[CmdletBinding()]
param(
    [switch]$Help,
    [switch]$DryRun,
    [switch]$Deep,
    [Parameter(Position = 0, ValueFromRemainingArguments)][string[]]$Modules,
    [string]$PcName,
    [string]$Root,
    [string]$HomeDir,
    [string]$AppDir,
    [string]$Msys2Root
)

$ErrorActionPreference = 'Stop'
$ProgressPreference    = 'SilentlyContinue'
[Net.ServicePointManager]::SecurityProtocol = [Net.SecurityProtocolType]::Tls12

$CfgSpec = [ordered]@{
    Root      = @{ Default = 'D:\';      Flag = '-Root DIR';      Text = 'data drive for profile folders' }
    HomeDir   = @{ Follow  = 'Root';     Flag = '-HomeDir DIR';   Text = 'HOME value' }
    AppDir    = @{ Default = 'C:\APPS';  Flag = '-AppDir DIR';    Text = 'folder for portable apps' }
    Msys2Root = @{ Default = 'C:\MSYS2'; Flag = '-Msys2Root DIR'; Text = 'MSYS2 folder' }
    PcName    = @{ Default = 'svwin';    Flag = '-PcName NAME';   Text = 'computer name' }
}

$HomeGiven   = $PSBoundParameters.ContainsKey('HomeDir')
$PcNameGiven = $PSBoundParameters.ContainsKey('PcName')

$script:dry = [bool]$DryRun
$script:n   = 0

# ---------------------------------------------------------------- host facts

$sys = & {
    $cs = Get-CimInstance Win32_ComputerSystem -EA 0
    $cv = Get-ItemProperty 'HKLM:\SOFTWARE\Microsoft\Windows NT\CurrentVersion' -EA 0

    $build = 0
    if ($cv -and ($cv.CurrentBuildNumber -as [int])) { $build = [int]$cv.CurrentBuildNumber }
    else { $build = [Environment]::OSVersion.Version.Build }

    $version = if ($build -ge 22000) { 11 } else { 10 }
    [pscustomobject]@{
        Version = $version
        Build   = $build
        Release = if ($cv -and $cv.DisplayVersion) { $cv.DisplayVersion } else { "$build" }
        IsWin10 = ($version -eq 10)
        IsWin11 = ($version -eq 11)
        Vendor  = if ($cs -and $cs.Manufacturer) { $cs.Manufacturer.Trim() } else { 'unknown' }
        Model   = if ($cs -and $cs.Model) { $cs.Model.Trim() } else { 'unknown' }
    }
}

# ---------------------------------------------------------------- helpers

function Step ($title, [scriptblock]$Action) {
    if ($null -ne $Action) {
        $script:n++
        if ($script:dry) { Write-Host "  - $Title" -ForegroundColor Gray; return }
        Write-Host "  + $Title" -ForegroundColor DarkGray
        & $Action
        return
    }
    if ($Title -is [scriptblock]) {
        & $Title
        return
    }
    if ($Title -match '^ *!') {
        Write-Host "  $Title" -ForegroundColor Yellow
    }
    elseif ($Title -match '^ *[^\w\s]') {
        Write-Host "  $Title" -ForegroundColor DarkGray
    }
    else {
        Write-Host "`n== $Title" -ForegroundColor Cyan
    }
}

function As-Dir([string]$Path) {
    if ($Path -match '^[A-Za-z]:$') { $Path + '\' } else { $Path }
}

function Tick-Host([string]$Text, [switch]$Done) {
    Write-Host ("`r    $Text") -NoNewline
    if ($Done) { Write-Host '' }
}

function Get-FeatureState([string]$Name) {
    $dism = Join-Path $env:SystemRoot 'System32\Dism.exe'
    foreach ($line in (& $dism /online /get-featureinfo "/featurename:$Name" /English 2>$null)) {
        if ($line -match '^\s*State\s*:\s*(.+?)\s*$') { return $Matches[1] }
    }
    'Disabled'
}

# Write-Text <Path> <Content> [-Bom | -Ascii] [-Append | -Prepend] [-NoNewline]
#   Content   string; string[] (one line per item); any other value is JSON (depth 20)
#   encoding  UTF-8 without BOM by default; -Bom adds a BOM, -Ascii writes 7-bit ASCII
function Write-Text ([Parameter(Mandatory, Position = 0)][string]$Path, [Parameter(Position = 1)][AllowNull()]$Content, [switch]$Bom, [switch]$Ascii, [switch]$Append, [switch]$Prepend, [switch]$NoNewline) {
    if ($Bom -and $Ascii) { throw 'Write-Text: -Bom and -Ascii are exclusive' }
    if ($Append -and $Prepend) { throw 'Write-Text: -Append and -Prepend are exclusive' }
    if ($script:dry) { return }

    $text = if ($null -eq $Content) { '' }
            elseif ($Content -is [string]) { $Content }
            elseif ($Content -is [System.Collections.IDictionary]) { ConvertTo-Json -InputObject $Content -Depth 20 }
            elseif ($Content -is [System.Collections.IEnumerable]) {
                $lines = @($Content)
                if (@($lines | Where-Object { $_ -isnot [string] }).Count) {
                    ConvertTo-Json -InputObject $lines -Depth 20
                } else { $lines -join "`n" }
            }
            else { ConvertTo-Json -InputObject $Content -Depth 20 }

    if (-not $NoNewline -and $text -and -not $text.EndsWith("`n")) { $text += "`n" }

    $enc = if ($Ascii) { [System.Text.Encoding]::ASCII }
           elseif ($Bom) { [System.Text.UTF8Encoding]::new($true) }
           else { [System.Text.UTF8Encoding]::new($false) }

    if ($Append -or $Prepend) {
        if (-not $text) { return }
        $old = if (Test-Path -LiteralPath $Path) { [System.IO.File]::ReadAllText($Path, $enc) } else { '' }
        if ($Append) {
            if ($old -and -not $old.EndsWith("`n")) { $old += "`n" }
            $text = $old + $text
        } elseif ($old) {
            if (-not $text.EndsWith("`n")) { $text += "`n" }
            $text += $old
        }
    }

    [System.IO.File]::WriteAllText($Path, $text, $enc)
}

# Reg <Path> <Name-or-map> [<Value>] [-Type Kind] [-Echo]
#   Name  'Value'             value under Path
#         'sub\Value'         value under Path\sub
#         'sub\'              default value of Path\sub
#         '(default)' or ''   default value of Path
#   Kind  inferred when omitted: int/long -> DWord, byte[] -> Binary, string[] -> MultiString, everything else -> String
#   Echo  one Step line per value (dry-run safe and counted); without it Reg is silent
function Reg {
    param([string]$Path, $Name, $Value, [string]$Type = '', [switch]$Echo)

    if ($null -eq $Name) { $Name = '' }
    if ($Name -isnot [System.Collections.IDictionary]) { $Name = @{ $Name = $Value } }
    elseif ($null -ne $Value) { throw 'Reg: a name map has no separate value' }

    $hives = @{
        HKCU = [Microsoft.Win32.Registry]::CurrentUser
        HKLM = [Microsoft.Win32.Registry]::LocalMachine
        HKU  = [Microsoft.Win32.Registry]::Users
    }

    foreach ($spec in $Name.Keys) {
        $s    = [string]$spec
        $v    = $Name[$spec]
        $i    = $s.LastIndexOf('\')
        $leaf = if ($i -ge 0) { $s.Substring($i + 1) } else { $s }
        if ($leaf -eq '(default)') { $leaf = '' }
        $key  = if ($i -ge 0) { "$($Path.TrimEnd('\'))\$($s.Substring(0, $i))" } else { $Path.TrimEnd('\') }
        if ($key -notmatch '^(?<hive>HKCU|HKLM|HKU):\\(?<sub>.+)$') { throw "unsupported registry path: $key" }

        $kind = if ($Type) { $Type }
                elseif ($v -is [byte[]]) { 'Binary' }
                elseif ($v -is [string[]]) { 'MultiString' }
                elseif ($v -is [int] -or $v -is [long]) { 'DWord' }
                else { 'String' }

        $root = $hives[$Matches['hive']]
        $sub  = $Matches['sub']
        $set  = {
            $k = $root.CreateSubKey($sub)
            if (-not $k) { throw "cannot create registry key: $key" }
            try { $k.SetValue($leaf, $v, [Microsoft.Win32.RegistryValueKind]$kind) } finally { $k.Close() }
        }

        $label = if ($leaf) { "$key\$leaf" } else { "$key (default)" }
        $write = {
            try { & $set }
            catch {
                $err = $_.Exception.Message
                $ok  = $false
                if ($leaf -and $kind -eq 'DWord') {
                    # UCPD protects some values; a renamed copy of reg.exe is not matched by it
                    $tmp = Join-Path $env:TEMP ('reg_' + [guid]::NewGuid().ToString('N') + '.exe')
                    try {
                        Copy-Item -LiteralPath "$env:SystemRoot\System32\reg.exe" -Destination $tmp -Force
                        & $tmp add ($key -replace '^(HKCU|HKLM|HKU):', '$1') /v $leaf /t REG_DWORD /d $v /f | Out-Null
                        $ok = (-not $LASTEXITCODE)
                    } catch { } finally { Remove-Item -LiteralPath $tmp -Force -EA SilentlyContinue }
                }
                if (-not $ok) { Step "! cannot set $label : $err" }
            }
        }
        if ($Echo) { Step "$label = $v" $write } elseif (-not $script:dry) { & $write }
    }
}

function Ensure-WinGet {
    if (Get-Command winget -EA 0) { return }
    Step 'install winget' {
        # from store
        start ms-windows-store://pdp/?productid=9NBLGGH4NNS1

        # via winget-install
        #irm https://asheroto.com/winget | iex

        if (-not (Get-Command winget -EA 0)) {
            throw 'winget is still not on PATH: open a new shell and re-run'
        }
    }
}

function Curl-Get {
    param(
        [Parameter(Position = 0)][string]$Url,
        [Parameter(Position = 1, ValueFromRemainingArguments)][string[]]$Arguments = @(),
        [switch]$Inno,
        [string]$App,
        [scriptblock]$Then,
        [int]$Timeout
    )
    if (-not $Url) { throw 'Install-App: a download URL is required' }

    $name   = [IO.Path]::GetFileName(([uri]$Url).AbsolutePath)
    $file   = Join-Path $env:TEMP $name
    $result = [pscustomobject]@{ File = $file; ExitCode = $null; App = $null }
    try {
        Invoke-Curl $Url $file
        $msi = $name -like '*.msi'
        $run = if ($msi) { @('/i', "`"$file`"", '/qn', '/norestart') + $Arguments }
               elseif ($Inno) { @('/VERYSILENT', '/SUPPRESSMSGBOXES', '/NORESTART') + $Arguments }
               else { $Arguments }
        $proc = if ($msi) { Start-Process (Join-Path $env:SystemRoot 'System32\msiexec.exe') -WindowStyle Hidden -PassThru -ArgumentList $run }
                else { Start-Process $file -PassThru -ArgumentList $run }
        $clock = [Diagnostics.Stopwatch]::StartNew()
        while (-not $proc.HasExited -and -not ($Timeout -and $clock.Elapsed.TotalSeconds -ge $Timeout)) {
            Tick-Host ("installing $name ... {0}s" -f [int]$clock.Elapsed.TotalSeconds)
            Start-Sleep -Seconds 1
        }
        Tick-Host ("installing $name ... done in {0}s" -f [int]$clock.Elapsed.TotalSeconds) -Done
        if (-not $proc.HasExited) {
            Stop-Process -Id $proc.Id -Force -EA SilentlyContinue
            $proc.WaitForExit(5000) | Out-Null
            throw "${name}: still running after ${Timeout}s"
        }
        $result.ExitCode = $proc.ExitCode
        if ($proc.ExitCode -notin 0, 3010) { throw "${name}: installer exited $($proc.ExitCode)" }
        if ($App) { $result.App = Get-Installed $App; if (-not $result.App) { throw "${name}: no installed app matches $App" } }
        if ($Then) { $result | ForEach-Object { & $Then $_ } }
    } finally {
        Remove-Item -LiteralPath $file -Force -EA SilentlyContinue
    }
}

function Win-Get {
    param(
        [Parameter(Position = 0)][string]$Id,
        [Parameter(Position = 1, ValueFromRemainingArguments)][string[]]$Extra = @()
    )
    if (-not $Id) { throw 'Win-Get: package id is required' }

    $defaults = @(
        @{ opt = '-e';                          cands = @('-e', '--exact') }
        @{ opt = '--source'; value = 'winget';  cands = @('-s', '--source') }
        @{ opt = '--accept-package-agreements'; cands = @('--accept-package-agreements') }
        @{ opt = '--accept-source-agreements';  cands = @('--accept-source-agreements') }
        @{ opt = '--disable-interactivity';     cands = @('--disable-interactivity', '-i', '--interactive') }
        @{ opt = '--silent';                    cands = @('-h', '--silent', '-i', '--interactive') }
    )

    $wgArgs = @("install", "--id", $Id)
    foreach ($d in $defaults) {
        if (@($Extra | Where-Object { $d.cands -contains $_ }).Count) { continue }
        $wgArgs += $d.opt
        if ($d.value) { $wgArgs += $d.value }
    }
    $wgArgs += @($Extra)

    Step ('winget ' + ($wgArgs -join ' ')) {
        winget @wgArgs
        switch ($LASTEXITCODE) {
            0           { }
            -1978335189 { Step "= skip $Id (no newer version in the configured sources)" }
            -1978335135 { Step "= skip $Id (already installed)" }
            -1978334963 { Step "= skip $Id (another version is already installed)" }
            -1978334962 { Step "= skip $Id (a higher version is already installed)" }
            default     { Step "! winget returned $LASTEXITCODE for $Id" }
        }
    }
}

function Get-Installed([Parameter(Mandatory)][string]$Name) {
    Get-ItemProperty 'HKCU:\Software\Microsoft\Windows\CurrentVersion\Uninstall\*',
                     'HKLM:\Software\Microsoft\Windows\CurrentVersion\Uninstall\*',
                     'HKLM:\Software\WOW6432Node\Microsoft\Windows\CurrentVersion\Uninstall\*' -EA 0 |
        Where-Object { $_.DisplayName -like $Name } | Select-Object -First 1
}

function Merge-Json($old, $new) {
    if ($new -isnot [pscustomobject]) { return $new }
    if ($old -isnot [pscustomobject]) { $old = [pscustomobject]@{} }
    foreach ($p in $new.PSObject.Properties) {
        if ($p.Value -is [array]) {
            $old | Add-Member -NotePropertyName $p.Name -NotePropertyValue $p.Value -Force
        } else {
            $old | Add-Member -NotePropertyName $p.Name -NotePropertyValue (Merge-Json $old.($p.Name) $p.Value) -Force
        }
    }
    $old
}

function Prepend-Path([string[]]$Dir, [string]$Scope = 'Machine') {
    $cur = @([Environment]::GetEnvironmentVariable('Path', $Scope) -split ';' | Where-Object { $_ })
    $new = @($Dir) + @($cur | Where-Object { $Dir -notcontains $_ })
    if (($new -join ';') -eq ($cur -join ';')) {
        Step "= PATH already starts with $($Dir -join ';')"
    } else {
        Step "prepend PATH: $($Dir -join ';') ($Scope)" {
            [Environment]::SetEnvironmentVariable('Path', ($new -join ';'), $Scope)
        }
    }
    # this process too, so tools installed by the same run (msys2 git, winls, ...) resolve now
    if (-not $script:dry) {
        $env:Path = (@($Dir) + @($env:Path -split ';' | Where-Object { $_ -and $Dir -notcontains $_ })) -join ';'
    }
}

function Invoke-Curl {
    param(
        [Parameter(Mandatory, Position = 0)][string]$Url,
        [Parameter(Mandatory, Position = 1)][string]$Path,
        [string]$Name, [int]$Retry = 3, [int]$ConnectTimeout = 10, [switch]$NoProgress, [string[]]$Headers, [switch]$PassThru
    )
    if (-not $Name) { $Name = Split-Path -Leaf $Path }

    $curlArgs = @('-fL', '--retry', $Retry, '--connect-timeout', $ConnectTimeout)
    if ($NoProgress) { $curlArgs += '-sS' } else { $curlArgs += '--progress-bar' }
    foreach ($h in $Headers) { $curlArgs += @('-H', $h) }
    $curlArgs += @('-o', $Path, $Url)

    Step "= downloading $Url"
    & (Join-Path $env:SystemRoot 'System32\curl.exe') @curlArgs
    if ($LASTEXITCODE) { throw "$Name download failed ($LASTEXITCODE): $Url" }
    Step ("= saved {0:N1} MB -> {1}" -f ((Get-Item -LiteralPath $Path).Length / 1MB), $Path)
    if ($PassThru) { Get-Item -LiteralPath $Path }
}

function Set-KnownFolderPath([string]$Guid, [string]$Path) {
    if (-not ('DshSetKnownFolder' -as [type])) {
        Add-Type -TypeDefinition @'
using System;
using System.Runtime.InteropServices;
public static class DshSetKnownFolder {
    [DllImport("shell32.dll", CharSet = CharSet.Unicode)]
    static extern int SHSetKnownFolderPath([MarshalAs(UnmanagedType.LPStruct)] Guid id, uint flags, IntPtr token, string path);
    public static bool Set(string id, string path) {
        return SHSetKnownFolderPath(new Guid(id), 0, IntPtr.Zero, path) == 0;
    }
}
'@ -ErrorAction SilentlyContinue
        if (-not ('DshSetKnownFolder' -as [type])) { return $false }
    }
    [DshSetKnownFolder]::Set($Guid, $Path)
}

# ---------------------------------------------------------------- config

$CfgKey  = 'HKLM:\SOFTWARE\WinPostInst'

$saved = Get-ItemProperty -LiteralPath $CfgKey -EA 0
$cfg   = [ordered]@{}
foreach ($name in $CfgSpec.Keys) {
    $rule = $CfgSpec[$name]
    $val  = if ($PSBoundParameters.ContainsKey($name)) { $PSBoundParameters[$name] }
            elseif ($rule.Follow -and $PSBoundParameters.ContainsKey($rule.Follow)) { $cfg[$rule.Follow] }
            elseif ($saved -and $saved.$name) { $saved.$name }
            elseif ($rule.Follow) { $cfg[$rule.Follow] }
            else { $rule.Default }
    $cfg[$name] = ([string]$val).TrimEnd('\')
    if (-not $cfg[$name]) { throw "$name must not be empty" }
}
if (-not $Help -and @($cfg.Keys | Where-Object { -not $saved -or $saved.$_ -ne $cfg[$_] }).Count) {
    Step "save defaults in $CfgKey" { Reg $CfgKey $cfg }
}
foreach ($name in $cfg.Keys) { Set-Variable -Name $name -Value $cfg[$name] }

# ---------------------------------------------------------------- folders

$Folders = @((As-Dir $Root), (As-Dir $HomeDir), (As-Dir $AppDir))

function Initialize-Folders {
    foreach ($path in @($Folders | Select-Object -Unique)) {
        if (Test-Path -LiteralPath $path) { continue }
        Step "mkdir $path" { New-Item -Path $path -ItemType Directory -Force | Out-Null }
    }
}

# ---------------------------------------------------------------- modules
# defmod <id> <desc> [-Cat <cat[,cat]>] [-When { <skip reason> }] { body }
#   Cat    categories; omitted = default. A module may sit in several.
#   When   returns a non-empty string to skip the module, nothing to run it
#   call order = run order (dependency order), never the selection order:
#   folders redirects the profile folders, sys sets HOME and PATH, then msys2
#   and pwsh write into $HomeDir. Keep new modules below those.

$script:mods = [ordered]@{}

function defmod {
    param(
        [Parameter(Mandatory, Position = 0)][string]$id,
        [Parameter(Mandatory, Position = 1)][string]$desc,
        [Parameter(Position = 2)][scriptblock]$Body,
        [string[]]$Cat,
        [scriptblock]$When
    )
    if ($script:mods.Contains($id)) { throw "defmod: duplicate module id '$id'" }
    if (-not $Body) { throw "defmod ${id}: a body scriptblock is required" }
    if (-not $Cat) { $Cat = @('default') }
    $script:mods[$id] = @{ desc = $desc; cat = @($Cat); when = $When; body = $Body }
}

defmod sys 'PATH and HOME and more' {
    Prepend-Path @("$HomeDir\.notes.d\bin\win", "$HomeDir\.emacs.d\bin\win", (As-Dir $AppDir))

    $scope = if ([Environment]::GetEnvironmentVariable('HOME', 'User')) { 'User' } else { 'Machine' }
    $cur   = [Environment]::GetEnvironmentVariable('HOME', $scope)
    $homeValue = As-Dir $HomeDir
    if ($cur -and ($cur.TrimEnd('\') -eq $HomeDir)) {
        Step "= HOME already $homeValue"
    } elseif ($HomeGiven) {
        Step "HOME = $homeValue ($scope)" { [Environment]::SetEnvironmentVariable('HOME', $homeValue, $scope) }
    } elseif (-not $cur) {
        Step "set HOME (default $homeValue)" {
            $v = Read-Host "HOME is not set - value (blank = $homeValue)"
            [Environment]::SetEnvironmentVariable('HOME', $(if ($v) { $v } else { $homeValue }), $scope)
        }
    } else {
        Step "= HOME stays $cur (pass -HomeDir to change it)"
    }

    Reg -Echo 'HKCU:\Software\Microsoft\Clipboard' EnableClipboardHistory 1
    Reg -Echo 'HKLM:\SYSTEM\CurrentControlSet\Control\FileSystem' LongPathsEnabled 1  # paths over 260 chars
    Reg -Echo 'HKLM:\SOFTWARE\Microsoft\Windows\CurrentVersion\AppModelUnlock' AllowDevelopmentWithoutDevLicense 1  # developer mode
    Reg -Echo 'HKLM:\SYSTEM\CurrentControlSet\Control\Session Manager\Power' HiberbootEnabled 0                      # no fast startup
    Reg -Echo 'HKCU:\Software\Microsoft\Windows\CurrentVersion\Explorer\Serialize' Startupdelayinmsec 1000           # shorter login startup delay
    Reg -Echo 'HKU:\S-1-5-20\Software\Microsoft\Windows\CurrentVersion\DeliveryOptimization\Settings' DownloadMode 0  # HTTP only, no P2P
    Reg -Echo 'HKCU:\Software\Microsoft\Windows\CurrentVersion\StorageSense\Parameters\StoragePolicy' '01' 0        # no automatic cleanup (clean module does it)

    Reg -Echo 'HKCU:\System\GameConfigStore' GameDVR_Enabled 0                               # no game DVR
    Reg -Echo 'HKCU:\Software\Microsoft\Windows\CurrentVersion\GameDVR' AppCaptureEnabled 0  # no background capture
    Reg -Echo 'HKCU:\Software\Microsoft\GameBar' ([ordered]@{ AutoGameModeEnabled = 1; AllowAutoGameMode   = 1 })
}

defmod explorer 'Explorer and StartMenu' {
    $advanced = [ordered]@{
        HideFileExt                   = 0   # show file extensions
        Hidden                        = 1   # show hidden files
        LaunchTo                      = 1   # open Explorer at This PC
        ShowTaskViewButton            = 0   # hide Task View
        NavPaneExpandToCurrentFolder  = 1   # tree follows current folder
        SharingWizardOn               = 0   # modern share sheet
        ShowSyncProviderNotifications = 0   # no "free up space" nags
        Start_TrackDocs               = 1   # recent documents in Start
        Start_AccountNotifications    = 0   # no account-related notifications
        Start_TrackProgs              = 0   # not record new apps
        Start_NotifyNewApps           = 0   # no "recently added" badge
        ShowRecent                    = 0   # no recent files in Quick access
        ShowFrequent                  = 0   # no frequent folders
        LastActiveClick               = 1   # clicking a button goes to the last active window
    }
    if ($sys.IsWin10) {
        $advanced += [ordered]@{
            TaskbarGlomLevel  = 1   # combine taskbar buttons when full
            ShowCortanaButton = 0   # hide the Cortana button
        }
    }
    if ($sys.IsWin11) {
        $advanced += [ordered]@{
            TaskbarDa                 = 0   # hide Widgets
            TaskbarMn                 = 0   # hide Chat
            TaskbarAl                 = 0   # taskbar buttons on the left
            ShowCopilotButton         = 0   # hide the Copilot button
            ShowSecondsInSystemClock  = 1   # tray clock with seconds
            Start_IrisRecommendations = 0   # no Start tip/shortcut ads
            TaskbarGlomLevel          = 1   # combine taskbar buttons when full (same as Win10)
            Start_Layout              = 1   # more pins, fewer recommendations
        }
    }
    Reg -Echo 'HKCU:\Software\Microsoft\Windows\CurrentVersion\Explorer\Advanced' $advanced

    if ($sys.IsWin11) {
        Reg -Echo 'HKCU:\Software\Microsoft\Windows\CurrentVersion\Explorer\Advanced\TaskbarDeveloperSettings' TaskbarEndTask 1  # End task in the taskbar menu
        Reg -Echo 'HKCU:\Software\Classes\CLSID\{86ca1aa0-34aa-4e8b-a509-50c905bae2a2}\InprocServer32' '(default)' ''          # classic context menu
        Reg -Echo 'HKCU:\Software\Classes\CLSID\{51668040-5e31-4023-bbe3-149163bd80f1}\InprocServer32' '(default)' ''          # required after KB5132061
        Reg -Echo 'HKCU:\Software\Microsoft\Windows\CurrentVersion\Start\Companions\Microsoft.YourPhone_8wekyb3d8bbwe' IsEnabled 0   # no Phone Link card in Start
        Reg -Echo 'HKCU:\Software\Policies\Microsoft\Windows\Explorer' HideRecommendedSection 1                # hide the whole "Recommended" block (22H2+)
        Reg -Echo 'HKLM:\SOFTWARE\Policies\Microsoft\Windows\Explorer' HideRecommendedPersonalizedSites 1     # recommended: not personalized (22H2+)
        Reg -Echo 'HKCU:\Software\Microsoft\Windows\CurrentVersion\Start' ShowRecentList 0                     # no "recently added" apps
    }

    Reg -Echo 'HKCU:\Software\Microsoft\Windows\CurrentVersion\Search' ([ordered]@{
        BingSearchEnabled    = 0   # no Bing results in Start
        CortanaConsent       = 0   # no Cortana consent
        SearchboxTaskbarMode = 0   # hide the taskbar search box
    })

    Reg -Echo 'HKCU:\Software\Microsoft\Windows\CurrentVersion\SearchSettings' ([ordered]@{
        IsDynamicSearchBoxEnabled    = 0   # no search highlights
        IsDeviceSearchHistoryEnabled = 0   # no local search history
        IsMSACloudSearchEnabled      = 0   # no personal cloud search
        IsAADCloudSearchEnabled      = 0   # no work cloud search
    })
    Reg -Echo 'HKCU:\Software\Policies\Microsoft\Windows\Explorer' DisableSearchBoxSuggestions 1   # no web results/autocomplete

    Reg -Echo 'HKCU:\Software\Microsoft\Windows\CurrentVersion\Notifications\Settings' ([ordered]@{
        'Windows.SystemToast.Suggested\Enabled'      = 0   # no "suggestion" toasts
        'Windows.SystemToast.BackupReminder\Enabled' = 0   # no "back up your files" nags
    })
    if ($sys.IsWin10) {
        Reg -Echo 'HKCU:\Software\Microsoft\Windows\CurrentVersion\Feeds' ShellFeedsTaskbarViewMode 2
        Reg -Echo 'HKLM:\SOFTWARE\Policies\Microsoft\Windows\Windows Feeds' EnableFeeds 0
    }
    Reg -Echo 'HKLM:\SOFTWARE\Policies\Microsoft\Windows\Explorer' HideRecentlyAddedApps 1   # no "Recently added" list

    $we = @(); $ask = $true
    try { $we = @(Get-AppxPackage -Name 'MicrosoftWindows.Client.WebExperience' -EA 0) } catch { $ask = $false }
    if ($we.Count) {
        Step "remove $($we[0].Name) (Widgets / news feed)" {
            try { Remove-AppxPackage $we[0].PackageFullName -EA SilentlyContinue } catch { }
        }
        if (-not $script:dry) {
            $left = @(); try { $left = @(Get-AppxPackage -Name 'MicrosoftWindows.Client.WebExperience' -EA 0) } catch { }
            if ($left.Count) { Step '! package still present (in use or blocked); taskbar entry stays hidden by TaskbarDa' }
        }
    } elseif ($ask) {
        Step '= no Widgets / news package (shell-only feed, hidden above)'
    } else {
        Step '! cannot query Appx; feed stays hidden by policy only'
    }

    Step 'navigation pane: no OneDrive entry' {
        Reg 'HKCU:\Software\Classes\CLSID\{018D5C66-4533-4307-9B53-224DE2ED1FE6}' 'System.IsPinnedToNameSpaceTree' 0
    }

    if ($sys.IsWin11) {
        foreach ($residual in 'Microsoft.StartExperiencesApp', 'Microsoft.WidgetsPlatformRuntime') {
            $rp = @(); try { $rp = @(Get-AppxPackage -Name $residual -EA 0) } catch { }
            if (-not $rp.Count) { Step "= no $residual"; continue }
            if (-not $script:dry -and $we.Count) {
                Step "= keep $residual (WebExperience is still installed)"
                continue
            }
            Step "remove $residual (Widgets residue)" {
                try { $rp | Remove-AppxPackage -EA SilentlyContinue } catch { Step "! $residual : $($_.Exception.Message)" }
            }
        }
    }

    foreach ($k in 'HKLM:\SOFTWARE\Microsoft\Windows\CurrentVersion\Explorer\Desktop\NameSpace\DelegateFolders\{F5FB2C77-0E2F-4A16-A381-3E560C68BC83}',
                   'HKLM:\SOFTWARE\Wow6432Node\Microsoft\Windows\CurrentVersion\Explorer\Desktop\NameSpace\DelegateFolders\{F5FB2C77-0E2F-4A16-A381-3E560C68BC83}') {
        if (-not (Test-Path -LiteralPath $k)) { continue }
        Step "hide duplicate removable drives: remove $k" {
            Remove-Item -LiteralPath $k -Recurse -Force -EA SilentlyContinue
        }
    }

    Step 'start folders: only Settings entry stays' {
        $settingsGuid = [guid]'52730886-51AA-4243-9F7B-2776584659D4'
        Reg 'HKCU:\Software\Microsoft\Windows\CurrentVersion\Start' VisiblePlaces $settingsGuid.ToByteArray() -Type Binary
    }

    foreach ($k in 'NewStartPanel', 'ClassicStartMenu') {
        Reg -Echo "HKCU:\Software\Microsoft\Windows\CurrentVersion\Explorer\HideDesktopIcons\$k" ([ordered]@{
            '{20D04FE0-3AEA-1069-A2D8-08002B30309D}' = 1   # hide This PC
            '{018D5C66-4533-4307-9B53-224DE2ED1FE6}' = 1   # hide OneDrive
            '{2cc5ca98-6485-489a-920e-b3e88a6ccce3}' = 1   # hide desktop Spotlight icon
        })
    }
}

defmod folders "shell folders -> $(As-Dir $Root)" {
    $usf = 'HKCU:\Software\Microsoft\Windows\CurrentVersion\Explorer\User Shell Folders'
    $sf  = 'HKCU:\Software\Microsoft\Windows\CurrentVersion\Explorer\Shell Folders'
    $fd  = 'HKLM:\SOFTWARE\Microsoft\Windows\CurrentVersion\Explorer\FolderDescriptions'

    $folders = [ordered]@{
        Desktop       = @('{B4BFCC3A-DB2C-424C-B029-7FE99A87C641}', 'Desktop')
        Personal      = @('{FDD39AD0-238F-46AF-ADB4-6C85480369C7}', 'Documents')
        'My Pictures' = @('{33E28130-4E1E-4676-835A-98395C3BC3BB}', 'Pictures')
        'My Music'    = @('{4BD8D571-6D19-48D3-BE97-422220080E43}', 'Music')
        'My Video'    = @('{18989B1D-99B5-455B-841C-AB7C74E4DDFC}', 'Videos')
        '{374DE290-123F-4565-9164-39C4925E467B}' = @('{374DE290-123F-4565-9164-39C4925E467B}', 'Downloads')
    }
    foreach ($f in $folders.GetEnumerator()) {
        $id, $dir = $f.Value
        $dest = "$Root\$dir"
        if (-not (Test-Path -LiteralPath $dest)) {
            Step "mkdir $dest" { New-Item $dest -ItemType Directory -Force | Out-Null }
        }
        Step "location $dir -> $dest" {
            if (-not (Set-KnownFolderPath $id $dest)) {
                Reg $usf $f.Key $dest ExpandString
            }
            Reg $sf $f.Key $dest String
        }
        foreach ($t in @(Get-ChildItem -LiteralPath $fd -EA 0 | Where-Object { (Get-ItemProperty -LiteralPath "$($_.PSPath)\PropertyBag" -EA 0).BaseFolderId -eq $id })) {
            $twin = $t.PSChildName
            Step "location $((Get-ItemProperty -LiteralPath "$fd\$twin" -EA 0).Name) -> $dest" {
                if (-not (Set-KnownFolderPath $twin $dest)) { Step "! $twin 未接受新位置" }
            }
        }
    }
    Step '! Move files manually, maybe restart is required'
}

defmod privacy 'telemetry, ad id, services' {
    Reg -Echo 'HKLM:\SOFTWARE\Policies\Microsoft\Windows' ([ordered]@{
        'DataCollection\AllowTelemetry'       = 0   # Home/Pro treat 0 as 1; only Enterprise/Education honor 0
        'LocationAndSensors\DisableLocation'  = 1   # location off
    })

    Reg -Echo 'HKCU:\Software\Microsoft\Windows\CurrentVersion' ([ordered]@{
        'AdvertisingInfo\Enabled'                         = 0   # no advertising id
        'BackgroundAccessApplications\GlobalUserDisabled' = 1   # no UWP in background
    })

    Reg -Echo 'HKCU:\Software\Microsoft\Windows\CurrentVersion\Privacy' ([ordered]@{
        TailoredExperiencesWithDiagnosticDataEnabled = 0   # no tailored tips
        PublishUserActivities                        = 0   # no local activity history
        UploadUserActivities                         = 0   # no activity upload
    })

    Reg -Echo 'HKCU:\Software\Microsoft\Siuf\Rules' NumberOfSIUFInPeriod 0  # never ask for feedback

    Reg -Echo 'HKCU:\Software\Microsoft\Windows\CurrentVersion\ContentDeliveryManager' ([ordered]@{
        SilentInstalledAppsEnabled       = 0   # no promoted Store apps installed behind your back
        OemPreInstalledAppsEnabled       = 0   # no OEM app pushes
        PreInstalledAppsEnabled          = 0   # no pre-installed app suggestions
        SoftLandingEnabled               = 0   # no "finish setting up" screen after updates
        RotatingLockScreenOverlayEnabled = 0   # no Spotlight tips on the lock screen
        'SubscribedContent-310093Enabled' = 0
        'SubscribedContent-338387Enabled' = 0
        'SubscribedContent-338388Enabled' = 0   # no suggestions in Settings
        'SubscribedContent-338389Enabled' = 0   # no Windows tips
        'SubscribedContent-338393Enabled' = 0
        'SubscribedContent-353694Enabled' = 0
        'SubscribedContent-353696Enabled' = 0
        'SubscribedContent-353698Enabled' = 0
        SystemPaneSuggestionsEnabled     = 0   # no suggestions in Start
    })
    Reg -Echo 'HKCU:\Software\Microsoft\Windows\CurrentVersion\UserProfileEngagement' ScoobeSystemSettingEnabled 0  # no "finish setting up" nags

    if ($sys.IsWin11) {
        Reg -Echo 'HKLM:\SOFTWARE\Policies\Microsoft\Windows\WindowsCopilot' TurnOffWindowsCopilot 1  # 23H2 policy; newer builds remove the app
        Reg -Echo 'HKLM:\SOFTWARE\Policies\Microsoft\Windows\WindowsAI' ([ordered]@{
            DisableAIDataAnalysis     = 1   # Recall: no screen snapshots
            AllowRecallEnablement     = 0   # Recall unavailable (24H2+)
            DisableClickToDo          = 1   # no Click to Do
            TurnOffSavingSnapshots    = 1   # 24H2: no snapshot saving at all
            RemoveMicrosoftCopilotApp = 1   # Pro/Enterprise/Education only
        })
        Reg -Echo 'HKCU:\Software\Policies\Microsoft\Windows\WindowsCopilot' TurnOffWindowsCopilot 1   # HKCU half of the pair
        Reg -Echo 'HKCU:\SOFTWARE\Policies\Microsoft\Windows\WindowsAI' ([ordered]@{
            DisableAIDataAnalysis = 1
            DisableClickToDo      = 1
        })
        Reg -Echo 'HKLM:\SOFTWARE\Policies\Microsoft\Windows\CloudContent' ([ordered]@{
            DisableCopilotPinScreen            = 1   # no Copilot pin
            DisableConsumerAccountStateContent = 1   # no Microsoft 365 promo card in Settings
        })
        Reg -Echo 'HKLM:\SOFTWARE\Policies\Microsoft\Dsh' AllowNewsAndInterests 0   # no widgets
    }

    foreach ($svc in 'DiagTrack', 'dmwappushservice') {
        Step "disable service $svc" {
            Set-Service $svc -StartupType Disabled -EA SilentlyContinue; Stop-Service $svc -Force -EA SilentlyContinue
        }
    }

    Reg -Echo 'HKLM:\SOFTWARE\Policies\Microsoft\Windows Defender\Spynet' SubmitSamplesConsent 2   # 2 = never send samples

    $taskPath  = '\Microsoft\Windows\Application Experience\'
    $taskNames = 'Microsoft Compatibility Appraiser', 'Microsoft Compatibility Appraiser Exp', 'ProgramDataUpdater', 'StartupAppTask'
    $running   = @(foreach ($t in $taskNames) {
        $st = Get-ScheduledTask -TaskPath $taskPath -TaskName $t -EA 0
        if ($st -and $st.State -ne 'Disabled') { $t }
    })
    if ($running.Count) {
        Step "disable $($running.Count) telemetry task(s)" {
            foreach ($t in $running) { Disable-ScheduledTask -TaskPath $taskPath -TaskName $t -EA 0 | Out-Null }
        }
    }
}

defmod power 'Power: timeouts, adaptive brightness off' {
    Step 'monitor off: 5 min on battery, 10 min on AC' {
        powercfg /change monitor-timeout-dc 5
        powercfg /change monitor-timeout-ac 10
    }
    Step 'sleep: 30 min on battery, never on AC' {
        powercfg /change standby-timeout-dc 30
        powercfg /change standby-timeout-ac 0
    }
    Step 'adaptive brightness off (AC and battery)' {
        powercfg /setacvalueindex SCHEME_CURRENT SUB_VIDEO ADAPTBRIGHT 0
        powercfg /setdcvalueindex SCHEME_CURRENT SUB_VIDEO ADAPTBRIGHT 0
        powercfg /setactive SCHEME_CURRENT
    }
}

defmod security 'security center' {
    $paths = @("$Msys2Root", "$AppDir\Emacs", "$HomeDir\.notes.d", "$HomeDir\.emacs.d", (Join-Path $Root 'Documents\VirtualMachines'))
    $have  = @()
    try { $have = @((Get-MpPreference -EA 0).ExclusionPath) } catch { }
    $new   = @($paths | Where-Object { $have -notcontains $_ })
    if ($new.Count) {
        Step "Defender exclusions: $($new.Count) to add" {
            try { Add-MpPreference -ExclusionPath $new }
            catch { Step "! cannot change Defender exclusions: $($_.Exception.Message)" }
        }
    }
}

defmod ime 'Disable host key ctrl+space' {
    foreach ($id in '00000010', '00000070') {
        foreach ($path in "HKCU:\Control Panel\Input Method\Hot Keys\$id", "HKU:\.DEFAULT\Control Panel\Input Method\Hot Keys\$id") {
            Step "hot key $id -> F24 in $path" {
                Reg $path ([ordered]@{
                    'Key Modifiers' = [byte[]](0x02, 0xC0, 0x00, 0x00)   # Ctrl
                    'Virtual Key'   = [byte[]](0x87, 0x00, 0x00, 0x00)   # F24
                    'Target IME'    = [byte[]](0x00, 0x00, 0x00, 0x00)
                }) -Type Binary
            }
        }
    }
}

defmod favors 'some favorites' {
    Reg -Echo 'HKCU:\Software\Microsoft\Windows\CurrentVersion\Applets\Regedit\Favorites' ([ordered]@{
        'Explorer'                 = '计算机\HKEY_CURRENT_USER\Software\Microsoft\Windows\CurrentVersion\Explorer'
        'CurrentVersion (User)'    = '计算机\HKEY_CURRENT_USER\SOFTWARE\Microsoft\Windows\CurrentVersion'
        'CurrentVersion (Machine)' = '计算机\HKEY_LOCAL_MACHINE\SOFTWARE\Microsoft\Windows\CurrentVersion'
        'CurrentVersion (NT)'      = '计算机\HKEY_LOCAL_MACHINE\SOFTWARE\Microsoft\Windows NT\CurrentVersion'
        'Environment (User)'       = '计算机\HKEY_CURRENT_USER\Environment'
        'Environment (Machine)'    = '计算机\HKEY_LOCAL_MACHINE\SYSTEM\CurrentControlSet\Control\Session Manager\Environment'
        'FileSystem'               = '计算机\HKEY_LOCAL_MACHINE\SYSTEM\CurrentControlSet\Control\FileSystem'
        'Services'                 = '计算机\HKEY_LOCAL_MACHINE\SYSTEM\CurrentControlSet\Services'
        'Classes_Directory'        = '计算机\HKEY_CURRENT_USER\Software\Classes\Directory'
        'Policies (Windows)'       = '计算机\HKEY_LOCAL_MACHINE\SOFTWARE\Policies\Microsoft\Windows'
        'UAC'                      = '计算机\HKEY_LOCAL_MACHINE\SOFTWARE\Microsoft\Windows\CurrentVersion\Policies\System'
        'Uninstall (User)'         = '计算机\HKEY_CURRENT_USER\SOFTWARE\Microsoft\Windows\CurrentVersion\Uninstall'
        'Uninstall (Machine)'      = '计算机\HKEY_LOCAL_MACHINE\SOFTWARE\Microsoft\Windows\CurrentVersion\Uninstall'
        'MMMMMEEEE'                = '计算机\HKEY_CURRENT_USER\Software\Microsoft\Windows\CurrentVersion\Applets\Regedit\Favorites'
    })
}

defmod debloat 'remove inbox Appx' {
    $apps = @(
        'Microsoft.MicrosoftOfficeHub', 'Microsoft.SkypeApp', 'Microsoft.ZuneMusic',
        'Microsoft.ZuneVideo', 'Microsoft.WindowsMaps', 'Microsoft.People', 'Microsoft.GetHelp',
        'Microsoft.Getstarted', 'Microsoft.Microsoft3DViewer', 'Microsoft.BingNews', 'Microsoft.BingWeather',
        'Microsoft.XboxApp', 'Microsoft.GamingApp', 'Microsoft.XboxGamingOverlay', 'Microsoft.XboxGameOverlay',
        'Microsoft.XboxSpeechToTextOverlay', 'Microsoft.YourPhone', 'MSTeams', 'MicrosoftTeams',
        'Clipchamp.Clipchamp', 'Microsoft.MicrosoftSolitaireCollection', 'Microsoft.WindowsFeedbackHub',
        'Microsoft.BingSearch', 'Microsoft.Copilot',
        'Microsoft.MicrosoftPCManager', 'Microsoft.PCManager', # both package identities exist
        'Microsoft.MixedReality.Portal',
        'Microsoft.PowerAutomateDesktop', 'Microsoft.Windows.DevHome', 'Microsoft.Office.OneNote',
        'Microsoft.Print3D', 'Microsoft.NetworkSpeedTest', 'Microsoft.M365Companions',
        'Microsoft.MSPaint' # Paint 3D, not Paint
    )
    if ($sys.IsWin10) { $apps += 'Microsoft.549981C3F5F10' } # Cortana app

    foreach ($name in $apps) {
        $pkg = @()
        try { $pkg = @(Get-AppxPackage -Name $name -EA 0) } catch { }
        if (-not $pkg.Count) { Step "= skip $name"; continue }
        Step "remove $name" {
            try { $pkg | Remove-AppxPackage -EA SilentlyContinue } catch { Step "! $name : $($_.Exception.Message)" }
        }
    }
}

defmod rename 'rename this computer' {
    $curName = $env:COMPUTERNAME
    $pending = (Get-ItemProperty 'HKLM:\SYSTEM\CurrentControlSet\Control\ComputerName\ComputerName' -Name ComputerName -EA 0).ComputerName
    if ($PcNameGiven) {
        if ($curName -eq $PcName) { Step "= computer name already $PcName" }
        elseif ($pending -eq $PcName) { Step "= rename to $PcName is pending, reboot to finish" }
        elseif ($PcName -notmatch '^[A-Za-z0-9-]{1,15}$') { throw "invalid computer name '$PcName': 1-15 letters, digits or -" }
        else {
            Step "rename $curName -> $PcName" {
                Rename-Computer -NewName $PcName -Force
            }
        }
    } elseif ($pending -and $pending -ne $curName) {
        Step "= rename to $pending is pending, reboot to finish"
    } elseif ($curName -match '^(DESKTOP|LAPTOP|WIN)-[A-Z0-9]{7,}$') {
        Step "ask for a computer name (now $curName, default $PcName)" {
            $new = Read-Host "Default name looks untouched - new name (blank = $PcName)"
            if (-not $new) { $new = $PcName }
            if ($new -notmatch '^[A-Za-z0-9-]{1,15}$') { throw "invalid computer name '$new': 1-15 letters, digits or -" }
            Rename-Computer -NewName $new -Force
        }
    } else {
        Step "- Nothing changed"
    }
} -When {
    if (-not ($PcNameGiven -or $env:COMPUTERNAME -match '^(DESKTOP|LAPTOP|WIN)-[A-Z0-9]{7,}$')) { "already renamed as $env:COMPUTERNAME" }
}

defmod winget 'winget: source config' {
    Ensure-WinGet
    $sources = (& winget source list 2>&1 | Out-String)
    if ($LASTEXITCODE) {
        Step '! cannot list winget sources; source left alone'
        return
    }
    if ($sources -match 'mirrors\.ustc\.edu\.cn') {
        Step '= winget source already USTC'
        return
    }
    Step 'use USTC winget source' {
        winget source remove winget | Out-Null
        winget source add winget https://mirrors.ustc.edu.cn/winget-source --trust-level trusted | Out-Null
        if ($LASTEXITCODE) {
            Step '! USTC source not added; restoring the default winget source'
            winget source add winget https://cdn.winget.microsoft.com/catalog | Out-Null
        }
    }
}

defmod pwsh 'pwsh and gsudo' -Cat basic {
    Win-Get gerardog.gsudo
    Win-Get 9MZ1SNWT0N5D --source msstore   # Microsoft.PowerShell, pwsh

    $dism = Join-Path $env:SystemRoot 'System32\Dism.exe'
    $ps2  = 'MicrosoftWindowsPowerShellV2Root'
    if ((Get-FeatureState $ps2) -match '^Enable') {
        Step "$dism /online /disable-feature /featurename:$ps2 /norestart /quiet" {
            & $dism /online /disable-feature "/featurename:$ps2" /norestart /quiet
            if ($LASTEXITCODE -notin 0, 3010) { throw "dism could not disable $ps2 ($LASTEXITCODE)" }
        }
    }
    $ise = Join-Path $env:SystemRoot 'System32\WindowsPowerShell\v1.0\powershell_ise.exe'
    if (Test-Path -LiteralPath $ise) {
        $cap = 'Microsoft.Windows.PowerShell.ISE~~~~0.0.1.0'
        Step "$dism /online /remove-capability /capabilityname:$cap /quiet" {
            & $dism /online /remove-capability "/capabilityname:$cap" /quiet
            if ($LASTEXITCODE -notin 0, 3010) { throw "dism could not remove the ISE ($LASTEXITCODE)" }
        }
    }

    $profileDir  = "$Root\Documents\PowerShell"
    $profilePath = "$profileDir\Microsoft.PowerShell_profile.ps1"
    Step "= Powershell profile: $profilePath"
    if (-not (Test-Path -LiteralPath $profilePath)) {
        Step "write profile $profilePath" {
            New-Item -ItemType Directory -Path $profileDir -Force | Out-Null
            Write-Text $profilePath @("Set-PSReadLineOption -EditMode Emacs", "Set-Location '$(As-Dir $Root)'")
        }
    } else {
        Step "= profile already there"
    }

    Step 'menu: Open PowerShell 5 here' {
        $menu = [ordered]@{
            '(default)' = '在 PowerShell 5 中打开'
            'Extended'  = ''
            'Icon'      = "powershell.exe"
            'command\'  = 'powershell.exe -NoExit -Command Set-Location -LiteralPath "%V"'
        }
        Reg 'HKLM:\Software\Classes\Directory\shell\2OpenPwsh5Here' $menu
        Reg 'HKLM:\Software\Classes\Directory\Background\shell\2OpenPwsh5Here' $menu
    }

    Step 'menu: hide the built-in Powershell verbs' {
        foreach ($key in 'Directory\shell\Powershell', 'Directory\Background\shell\Powershell', 'Drive\shell\Powershell') {
            Reg "HKCU:\Software\Classes\$key" 'LegacyDisable' ''
        }
    }
}

defmod wt 'Windows Terminal: install' -Cat basic {
    Win-Get 9N0DX20HK701 --source msstore   # Microsoft.WindowsTerminal
    if (-not $script:dry -and -not (Get-Command wt.exe -EA 0)) {
        throw 'Windows Terminal is not ready: wt.exe not found (open a new shell and re-run the terminal module)'
    }
} -When {
    if (Get-Command wt.exe -EA 0) { 'already installed' }
}

defmod edge 'Edge: latest build, extensions' -Cat basic {
    $exe = "${env:ProgramFiles(x86)}\Microsoft\Edge\Application\msedge.exe", "$env:ProgramFiles\Microsoft\Edge\Application\msedge.exe", "$env:LOCALAPPDATA\Microsoft\Edge\Application\msedge.exe" |
        Where-Object { Test-Path -LiteralPath $_ } | Select-Object -First 1
    if (-not $exe) { Step '! Microsoft Edge is not installed'; return }

    $before  = (Get-Item -LiteralPath $exe -EA 0).VersionInfo.ProductVersion
    $from    = if ($before) { $before } else { 'unknown' }
    $edge    = Split-Path -Parent (Split-Path -Parent $exe)                 # ...\Microsoft\Edge
    $updater = Join-Path (Split-Path -Parent $edge) 'EdgeUpdate\MicrosoftEdgeUpdate.exe'
    $cache   = Join-Path (Split-Path -Parent $edge) 'EdgeUpdate\Download'

    $latest = $null
    $why    = $null
    try {
        $feed   = Invoke-RestMethod 'https://edgeupdates.microsoft.com/api/products?view=enterprise' -UseBasicParsing -TimeoutSec 15
        $latest = @($feed | Where-Object Product -eq 'Stable' | ForEach-Object { $_.Releases } | Where-Object { $_.Platform -eq 'Windows' } |
                    ForEach-Object { $_.ProductVersion -as [version] } | Where-Object { $_ } | Sort-Object -Descending)[0]
    } catch { $why = $_.Exception.Message }

    $old = $before -as [version]
    if (-not $latest) {
        Step "! cannot check for a newer Edge: $why"
    } elseif ($old -and $old -ge $latest) {
        Step "= Edge $from is the latest"
    } elseif (-not (Test-Path -LiteralPath $updater)) {
        Step '! Edge updater not found: update Edge manually'
    } else {
        $pkg = (Get-ChildItem -LiteralPath (Join-Path $cache '{56EB18F8-B008-4CBD-B6D2-8C97FE7E9062}') -Recurse -Filter "*$latest*.exe" -File -EA 0 | Measure-Object Length -Sum).Sum
        if ($pkg) { Step "= installer already cached: $([math]::Round($pkg / 1MB)) MB" }
        Step "install Edge $latest over $from" {
            Get-Process msedge -EA 0 | Stop-Process -Force -EA SilentlyContinue
            $have = (Get-ChildItem -LiteralPath $cache -Recurse -File -EA 0 | Measure-Object Length -Sum).Sum
            $proc = Start-Process -FilePath $updater -WindowStyle Hidden -PassThru -ArgumentList "/silent /install appguid={56EB18F8-B008-4CBD-B6D2-8C97FE7E9062}&appname=Microsoft%20Edge&needsadmin=True&repairtype=windowsonlinerepair /installsource windows"
            $t0   = Get-Date
            for ($i = 0; -not $proc.WaitForExit(3000); $i++) {
                $mb = ((Get-ChildItem -LiteralPath $cache -Recurse -File -EA 0 | Measure-Object Length -Sum).Sum - $have) / 1MB
                Tick-Host ("installing Edge ... {0}  {1}s  {2:N0} MB" -f '-\|/'[$i % 4], [int](((Get-Date) - $t0).TotalSeconds), [math]::Max(0, $mb))
                if (((Get-Date) - $t0).TotalMinutes -ge 20) { Step '! still running after 20 min: left alone'; break }
            }
            Tick-Host ("installing Edge ... done in {0}s" -f [int](((Get-Date) - $t0).TotalSeconds)) -Done
            if ($proc.HasExited -and $proc.ExitCode) { Step "! Edge install exited $($proc.ExitCode)" }
            $after = (Get-Item -LiteralPath $exe -EA 0).VersionInfo.ProductVersion
            if ($after -ne $before) { Step "= Edge $from -> $after" }
            else { Step "! Edge is still ${from}: $(Join-Path $env:ProgramData 'Microsoft\EdgeUpdate\Log\MicrosoftEdgeUpdate.log')" }
        }
    }

    $store = 'https://edge.microsoft.com/extensionwebstorebase/v1/crx'
    $roots = 'SOFTWARE\Microsoft\Edge\Extensions', 'SOFTWARE\Wow6432Node\Microsoft\Edge\Extensions'
    $extensions = [ordered]@{
        Tampermonkey   = 'iikmkjmpaadaobahmlepeloendndfphd'
        EnterKeyMaster = 'fcbcklpmnoplglfegimeepmljaplpknb'
    }
    foreach ($name in $extensions.Keys) {
        $id = $extensions[$name]
        if (@($roots | ForEach-Object { (Get-ItemProperty "HKLM:\$_\$id" -EA 0).update_url }) -contains $store) { Step "= $name is kept by the Edge store"; continue }
        Step "add $name (Edge installs it from the store on start)" { $roots | ForEach-Object { Reg "HKLM:\$_\$id" 'update_url' $store } }
    }
}

defmod vcredist 'VC++ runtimes' -Cat basic {
    $runtimes = [ordered]@{
        'Microsoft.VCRedist.2005.x64'  = '8'
        'Microsoft.VCRedist.2008.x64'  = '9'
        'Microsoft.VCRedist.2010.x64'  = '10'
        'Microsoft.VCRedist.2012.x64'  = '11'
        'Microsoft.VCRedist.2013.x64'  = '12'
        'Microsoft.VCRedist.2015+.x64' = '14'
    }
    $vcr = @(Get-ItemProperty @('HKCU:\Software\Microsoft\Windows\CurrentVersion\Uninstall\*',
                                'HKLM:\Software\Microsoft\Windows\CurrentVersion\Uninstall\*',
                                'HKLM:\Software\WOW6432Node\Microsoft\Windows\CurrentVersion\Uninstall\*'
                               ) -EA 0 | Where-Object { $_.DisplayName -like '*Visual C++*Redistributable*' })
    foreach ($id in $runtimes.Keys) {
        $major = $runtimes[$id]
        if (@($vcr | Where-Object { $_.DisplayVersion -like "$major.*" }).Count) {
            Step "= skip $id (installed)"
            continue
        }
        Win-Get $id
    }
}

defmod hevc 'HEVC video extension: h265 codec' -Cat basic {
    Step 'install Microsoft.HEVCVideoExtension' {
        $name = 'Microsoft.HEVCVideoExtension_2.1.1161.0_neutral_~_8wekyb3d8bbwe.AppxBundle'
        $sha  = 'cd9e9c6988cebd834af0f5292ea93d79d28a06de'
        $sum  = 'AB79E740608266F7F169FF095D6D05EDCB7D79D60B10B1A5AAD093F0E48C4086'
        $path = Join-Path $env:TEMP $name
        $urls = "https://cdn.jsdelivr.net/gh/dragonyue0417/Microsoft-HEVC-Video-Extension-Appx-Backup@$sha/$($name.Replace('~', '%7E'))",
                "https://raw.githubusercontent.com/dragonyue0417/Microsoft-HEVC-Video-Extension-Appx-Backup/$sha/$($name.Replace('~', '%7E'))"
        foreach ($u in $urls) {
            try {
                Invoke-Curl $u $path -NoProgress -Retry 1 -ConnectTimeout 5
                if ((Get-FileHash $path -Algorithm SHA256).Hash -ne $sum) { throw 'checksum mismatch' }
                break
            } catch { Remove-Item -LiteralPath $path -Force -EA SilentlyContinue }
        }
        if (-not (Test-Path -LiteralPath $path)) { Step '! cannot download the HEVC package'; return }

        try { Add-AppxPackage -Path $path -ErrorAction Stop; Step "= installed $name" }
        catch { Step "! $($_.Exception.Message)" }
        Remove-Item -LiteralPath $path -Force -EA SilentlyContinue
    }
} -When {
    try { if (Get-AppxPackage -Name 'Microsoft.HEVCVideoExtension*' -EA 0) { 'already installed' } } catch { }
}

defmod emacs.d 'pull .emacs.d from remote' -Cat dev {
    $emacsdest = "$HomeDir\.emacs.d"
    $emacsrepo = 'git@github.com:lorniu/.emacs.d'
    if (Test-Path -LiteralPath $emacsdest) {
        Step "= skip: $emacsdest already exists"
    } else {
        Step "clone $emacsrepo -> $emacsdest" {
            git clone $emacsrepo --recurse-submodules $emacsdest
        }
    }
}

defmod notes.d 'pull .notes.d from remote' -Cat dev {
    $notesdest = "$HomeDir\.notes.d"
    $notesrepo = 'git@ssh.bitbucket.org:lorniu/.notes'
    if (Test-Path -LiteralPath $notesdest) {
        Step "= skip: $notesdest already exists"
    } else {
        Step "clone $notesrepo -> $notesdest" {
            git clone $notesrepo --recurse-submodules $notesdest
        }
    }
}

defmod emacs 'Emacs: portable install and config' -Cat dev {
    $target = "$AppDir\Emacs"
    $mirror = 'https://mirrors.tuna.tsinghua.edu.cn/gnu/emacs'

    function Find-Emacs { Get-Item "$target\bin\runemacs.exe", "$target\*\bin\runemacs.exe" -EA 0 | Select-Object -First 1 -ExpandProperty FullName }

    $runemacs = Find-Emacs
    if (-not $runemacs) {
        try { $html = (Invoke-WebRequest "$mirror/" -UseBasicParsing -TimeoutSec 10).Content } catch { return }
        $versions = [regex]::Matches($html, 'emacs-(\d+\.\d+)\.tar\.xz') | ForEach-Object { [version]$_.Groups[1].Value } | Sort-Object -Descending -Unique | Select-Object -First 5
        if (-not $versions) { throw "cannot read Emacs releases from $mirror/" }
        $version = $versions[0].ToString()

        if (-not $script:dry) {
            $dir = Read-Host "Emacs install dir (blank = $target)"
            if ($dir) {
                $target = $dir.TrimEnd('\')
                $runemacs = Find-Emacs
            }
            if (-not $runemacs) {
                $list = $versions -join ', '
                do {
                    $ver  = (Read-Host "Emacs version [$list] (blank = $version, or a major like $($version.Split('.')[0]))").Trim()
                    $pick = if ($ver) { @($versions | Where-Object { $_.ToString().StartsWith($ver) }) | Select-Object -First 1 } else { $versions[0] }
                    if (-not $pick) { Step "! choose one of: $list" }
                } until ($pick)
                $version = $pick.ToString()
            }
        }
    }
    if (-not $runemacs) {
        Step "install Emacs $version -> $target" {
            $url = "$mirror/windows/emacs-$($version.Split('.')[0])/emacs-$version.zip"
            $tar = Join-Path $env:SystemRoot 'System32\tar.exe'
            $zip = Join-Path $env:TEMP "emacs-$version.zip"
            New-Item $target -ItemType Directory -Force | Out-Null
            Invoke-Curl $url $zip -Name 'Emacs'
            & $tar -xf $zip -C $target
            if ($LASTEXITCODE) { throw "extract failed ($LASTEXITCODE): $zip" }
            Remove-Item $zip -Force
        }
        $runemacs = if ($script:dry) { "$target\bin\runemacs.exe" } else { Find-Emacs }
        if (-not $script:dry -and -not $runemacs) { throw "no runemacs.exe under $target after extraction" }
    } else {
        Step "= Emacs already installed: $runemacs"
    }

    $clientw = "$(Split-Path $runemacs)\emacsclientw.exe"
    $server  = "$HomeDir\.emacs.d\.var\server\server"

    Step "EMACS_SERVER_FILE = $server (Machine)" {
        [Environment]::SetEnvironmentVariable('EMACS_SERVER_FILE', $server, 'Machine')
    }

    Step "ALTERNATE_EDITOR = $runemacs" {
        Reg 'HKCU:\SOFTWARE\GNU\Emacs' 'ALTERNATE_EDITOR' $runemacs
    }

    Step 'menu: Edit with Emacs' {
        foreach ($sub in '*', 'Directory', 'Directory\Background') {
            $bg    = $sub -eq 'Directory\Background'
            $label = if ($bg) { '使用 Emacs 编辑' } else { '使用 &Emacs 编辑' }
            $arg   = if ($bg) { '%V' } else { '%1' }
            Reg "HKCU:\Software\Classes\$sub\shell\Emacs" ([ordered]@{
                '(default)' = $label
                'Icon'      = $clientw
                'command\'  = ('"{0}" -n "{1}"' -f $clientw, $arg)
            })
        }
    }

    Step 'menu: org-protocol handler' {
        Reg "HKCU:\Software\Classes\org-protocol" ([ordered]@{
            '(default)'           = 'URL:Org Protocol'
            'URL Protocol'        = ''
            'shell\open\command\' = ('"{0}" "%1"' -f $clientw)
        })
    }

    Step 'menu: hide the built-in Edit verbs' {
        @('batfile', 'cmdfile', 'regfile', 'JSFile', 'JSEFile', 'VBSFile', 'VBEFile', 'WSFFile', 'Windows.XamlDocument', 'Windows.Xbap',
          'Paint.Picture', 'PBrush', 'RDP.File', 'group_wab_auto_file', 'Applications\notepad.exe', 'Applications\mspaint.exe', 'SystemFileAssociations\text',
          'SystemFileAssociations\image', 'SystemFileAssociations\.ps1', 'SystemFileAssociations\.psd1', 'SystemFileAssociations\.psm1'
         ) | ForEach-Object { Reg "HKCU:\Software\Classes\$_\shell\edit" 'LegacyDisable' '' }
    }

    Step 'menu: folder -> open in new window' {
        Reg "HKCU:\Software\Classes\Folder\shell\opennewwindow" 'MUIVerb' '在新窗口打开'
    }

    Step "alias: eee as $clientw" {
        if (Get-Command winls.exe -EA 0) {
            & winls "MSYSTEM=UCRT64 $clientw" "$AppDir\eee" -f -q -0 "MSYSTEM=UCRT64 $runemacs"
        } else {
            Step '! winls.exe not found: alias to eee skipped'
        }
    }
}

defmod msys2 'MSYS2: install and config' -Cat dev {
    $app    = Get-Installed "MSYS2*"
    $fresh  = -not $app
    $target = if ($app) { $app.InstallLocation } else { $Msys2Root }
    if (-not $target) { throw "MSYS2 is installed but has no InstallLocation: $($app.PSPath)" }
    $target = $target.TrimEnd('\')

    if ($fresh) {
        Step "install MSYS2 -> $target" {
            Curl-Get 'https://mirrors.hust.edu.cn/msys2/distrib/msys2-x86_64-latest.exe' in --confirm-command --accept-messages --root ($target -replace '\\', '/')
        }
        if (-not $script:dry) {
            $app = Get-Installed "MSYS2*"
            if (-not $app.InstallLocation) { throw 'MSYS2 installer did not register an InstallLocation' }
            $target = $app.InstallLocation.TrimEnd('\')
        }
    }
    if (-not $script:dry -and -not (Test-Path -LiteralPath "$target\usr\bin\pacman.exe")) {
        throw "MSYS2 is incomplete: $target\usr\bin\pacman.exe is missing; uninstall it and re-run"
    }
    $script:Msys2Root = $target

    Step 'keep only [msys] and [ucrt64]' {
        $conf = "$target\etc\pacman.conf"
        $on   = $true
        $out  = foreach ($line in Get-Content -LiteralPath $conf) {
            if ($line -match '^\[(.+)\]') { $on = $Matches[1] -match '^(options|msys|ucrt64)$' }
            if ($on -or $line -match '^\s*(#|$)') { $line } else { "#$line" }
        }
        Write-Text $conf $out

        foreach ($name in 'mingw32', 'mingw64', 'clang32', 'clang64', 'clangarm64') {
            Remove-Item "$target\$name.exe", "$target\$name.ini", "$target\$name.ico" -Force -EA SilentlyContinue
            Remove-Item "$target\$name" -Recurse -Force -EA SilentlyContinue
        }
    }

    Step 'optimize pacman mirrors: USTC first' {
        $mirrors = @{
            msys  = @('https://mirrors.ustc.edu.cn/msys2/msys/$arch/',  'https://mirror.msys2.org/msys/$arch/')
            mingw = @('https://mirrors.ustc.edu.cn/msys2/mingw/$repo/', 'https://mirror.msys2.org/mingw/$repo/')
        }
        foreach ($file in $mirrors.Keys) {
            Write-Text "$target\etc\pacman.d\mirrorlist.$file" ($mirrors[$file] | ForEach-Object { "Server = $_" })
        }
    }

    $bash = "$target\usr\bin\bash.exe"
    $caBundle = "$target\usr\ssl\certs\ca-bundle.crt"
    if (-not $script:dry -and -not (Get-Item -LiteralPath $caBundle -EA 0).Length) {
        Step 'repair ca-certificates from the package cache' {
            & $bash --login -c 'pacman -S --noconfirm ca-certificates'
            if ($LASTEXITCODE -or -not (Get-Item -LiteralPath $caBundle -EA 0).Length) {
                throw 'cannot repair ca-certificates: uninstall MSYS2 and re-run'
            }
        }
    }

    if ($fresh) {
        if (-not (Test-Path -LiteralPath "$target\etc\pacman.d\gnupg\pubring.kbx")) {
            Step 'initialize the pacman keyring' {
                & $bash --login -c 'pacman-key --init && pacman-key --populate msys2'
                if ($LASTEXITCODE) { throw "pacman-key initialization failed: $LASTEXITCODE" }
            }
        }
        for ($i = 1; $i -le 2; $i++) {
            Step "pacman -Syyu ($i/2)" { & $bash --login -c 'pacman -Syyu --noconfirm' }
        }
    }

    Step 'pacman -S git (and other common utils)' {
        & $bash --login -c 'pacman -S --noconfirm --needed vim openssh base-devel mingw-w64-ucrt-x86_64-ripgrep mingw-w64-ucrt-x86_64-git mingw-w64-ucrt-x86_64-gcc mingw-w64-ucrt-x86_64-aria2 mingw-w64-ucrt-x86_64-python'
        if ($LASTEXITCODE) { throw "pacman -S failed: $LASTEXITCODE" }
    }

    Step "nsswitch db_home = $(As-Dir $HomeDir)" {
        $posix = ($HomeDir -replace '\\', '/') -replace ' ', '%_'
        if ($posix -match '^([A-Za-z]):(.*)$') { $posix = '/' + $Matches[1].ToLower() + $Matches[2] }
        $conf  = "$target\etc\nsswitch.conf"
        $lines = @(Get-Content -LiteralPath $conf | Where-Object { $_ -notmatch '^\s*#?\s*db_home\s*:' })
        $lines += "db_home: $posix"
        Write-Text $conf $lines
    }

    $seed = Join-Path $HomeDir '.notes.d\share\windows\msys2'
    if (Test-Path -LiteralPath $seed) {
        Step "seed $(As-Dir $HomeDir) from $seed" {
            foreach ($f in Get-ChildItem -LiteralPath $seed -Recurse -File) {
                $dest = Join-Path $HomeDir $f.FullName.Substring($seed.Length + 1)
                if (Test-Path -LiteralPath $dest) { continue }
                New-Item -Path (Split-Path $dest) -ItemType Directory -Force | Out-Null
                Copy-Item -LiteralPath $f.FullName -Destination $dest
            }
        }
    }

    Prepend-Path @("$target\ucrt64\bin", "$target\usr\bin")

    Step 'env:MSYS2_PATH_TYPE = inherit' {
        [Environment]::SetEnvironmentVariable('MSYS2_PATH_TYPE', 'inherit', 'Machine')
    }

    Step 'alias for the Run dialog: mmd = ucrt64.exe' {
        Reg 'HKLM:\SOFTWARE\Microsoft\Windows\CurrentVersion\App Paths\mmd.exe' -Value "$target\ucrt64.exe"
    }

    Step 'add profile [ucrt64.json] for WindowsTerminal' {
        $dir = Join-Path $env:LOCALAPPDATA 'Microsoft\Windows Terminal\Fragments\MSYS2'
        $json = @"
{
  "profiles": [
    {
      "guid": "{6a3f9c2e-8b1d-4c7a-9e5f-2d0b4a8c1e73}",
      "name": "msys2",
      "commandline": "$target\msys2_shell.cmd -defterm -here -no-start -ucrt64",
      "startingDirectory": "$(As-Dir $HomeDir)",
      "icon": "$target\ucrt64.ico"
    }
  ]
}
"@ -replace '\\', '/'
        New-Item -ItemType Directory -Path $dir -Force | Out-Null
        Write-Text "$dir\ucrt64.json" $json
    }

    $menu = [ordered]@{
        '(default)' = '在终端中打开(MSYS2)'
        'Extended'  = ''
        'Icon'      = "$target\ucrt64.ico"
        'command\'  = 'wt.exe -p msys2 -d "%V"'
    }
    Step 'menu: Open Terminal as MSYS2 (folder)' {
        Reg 'HKLM:\Software\Classes\Directory\shell\1OpenTerminalHereMSYS2' $menu
    }

    Step 'menu: Open Terminal as MSYS2 (background)' {
        Reg 'HKLM:\Software\Classes\Directory\Background\shell\1OpenTerminalHereMSYS2' $menu
    }
}

defmod dsh 'DeepSeek Harness: install and config' -Cat app {
    $plugins = @(
        'dshmarket',
        'dsh-ctrl-enter-submit',
        'dsh-context',
        'dsh-cost-meter',
        'dsh-notify-me',
        '@michengai/dsh-btw',
        'dsh-rewind-plugin',
        'dsh-auto-approve',
        '@linxin666/dsh-session-archive',
        '@copylee/dsh-office'
    ) | ForEach-Object {
        $at = $_.IndexOf('@', 1)
        $name = if ($at -lt 0) { $_ } else { $_.Substring(0, $at) }
        $spec = if ($at -lt 0) { "$_@latest" } else { $_ }
        [pscustomobject]@{ Name = $name; Spec = $spec }
    }

    function Get-DshFeed {
        $file = Join-Path $env:TEMP 'dsh-develop.yml'
        try {
            Invoke-Curl 'https://download.deepseek.com/dsh-desk/feeds/win-x64/develop.yml' $file -NoProgress
            $text = Get-Content -LiteralPath $file -Raw
            $ver = [regex]::Match($text, '(?m)^version:\s*(\S+)').Groups[1].Value
            $url = [regex]::Match($text, '(?m)^path:\s*>-?\s*(\S+)').Groups[1].Value
            if (-not $ver -or -not $url) { throw 'unexpected feed format' }
            [pscustomobject]@{ Version = $ver; Url = $url }
        } finally {
            Remove-Item -LiteralPath $file -EA SilentlyContinue
        }
    }

    function Test-DshNewer([string]$New, [string]$Old) {
        $a = $New -split '-', 2
        $b = $Old -split '-', 2
        $d = ([version]$a[0]).CompareTo([version]$b[0])
        if ($d) { return ($d -gt 0) }
        if ($a.Count -ne $b.Count) { return ($a.Count -eq 1) }
        if ($a.Count -eq 1) { return $false }
        $x = $a[1] -split '\.'
        $y = $b[1] -split '\.'
        for ($i = 0; $i -lt [math]::Min($x.Count, $y.Count); $i++) {
            $n = if ($x[$i] -match '^\d+$' -and $y[$i] -match '^\d+$') { [int]$x[$i] - [int]$y[$i] }
                 else { [string]::CompareOrdinal($x[$i], $y[$i]) }
            if ($n) { return ($n -gt 0) }
        }
        $x.Count -gt $y.Count
    }

    $app   = Get-Installed 'DeepSeek Harness*'
    $fresh = -not $app
    if ($fresh) {
        try {
            Step 'install DSH desktop (develop feed)' {
                $feed = Get-DshFeed
                Step "= DSH desktop $($feed.Version)"
                Curl-Get $feed.Url '/S' -App 'DeepSeek Harness*'
            }
        } catch {
            Step "! develop feed install failed: $($_.Exception.Message)"
            Step 'install DSH desktop (winget)' { Win-Get DeepSeek.DeepSeekHarnessDesktop }
        }
    } else {
        $cur  = $app.DisplayVersion
        $feed = $null
        try { $feed = Get-DshFeed } catch { Step "! develop feed check failed: $($_.Exception.Message)" }
        if ($feed) {
            if (-not (Test-DshNewer $feed.Version $cur)) { Step "= DSH $cur is the latest" }
            elseif ($script:dry -or ((Read-Host "`n  DSH $cur -> $($feed.Version) available; upgrade? [y/N]") -match '^\s*y')) {
                Step "upgrade DSH $cur -> $($feed.Version)" { Curl-Get $feed.Url '/S' -App 'DeepSeek Harness*' }
            } else { Step "= DSH $cur kept" }
        }
    }
    if ($fresh -and -not $script:dry -and -not (Get-Installed 'DeepSeek Harness*')) {
        throw 'DeepSeek Harness install failed'
    }

    $profile = Join-Path $env:USERPROFILE '.dsh\profiles\desktop'
    if ($fresh -or -not (Test-Path "$profile\package.json")) {
        Step 'write DSH profile' {
            New-Item $profile -ItemType Directory -Force | Out-Null
            Write-Text "$profile\cordis.yml" '[]'
            Write-Text "$profile\cordis.patch.yml" '[]'
            Write-Text "$profile\pnpm-workspace.yaml" 'strictDepBuilds: false'
            Write-Text "$profile\package.json" '{ "name": "dsh-profile-desktop", "private": true, "dsh": { "profile": { "bundles": ["@deepseek-ai/dsh-base", "@deepseek-ai/dsh-web-app"] } } }'
        }
    }

    Step 'install/upgrade DSH plugins' {
        $dsh = Join-Path (Get-Installed 'DeepSeek Harness*').InstallLocation 'resources\runtime\cli\bin\dsh.cmd'
        $env:DSH_HOME = Join-Path $env:USERPROFILE '.dsh'
        $shell = Join-Path $env:SystemRoot 'System32\cmd.exe'
        $outLog = Join-Path $env:TEMP 'dsh-plugin-out.log'
        $errLog = Join-Path $env:TEMP 'dsh-plugin-err.log'
        $run = {
            param($Command)
            $p = Start-Process -FilePath $shell -ArgumentList '/c', ('""' + $dsh + '" ' + $Command + '"') -NoNewWindow -Wait -PassThru -RedirectStandardOutput $outLog -RedirectStandardError $errLog
            $p.ExitCode
        }
        $version = {
            param($Name)
            $file = Join-Path $profile ('node_modules\' + $Name.Replace('/', '\') + '\package.json')
            if (Test-Path -LiteralPath $file) { (Get-Content -LiteralPath $file -Raw | ConvertFrom-Json).version }
        }
        $failed = @()
        $todo   = $plugins
        if (-not @($plugins | Where-Object { -not (& $version $_.Name) })) {
            if ((Read-Host "`n  all $($plugins.Count) plugins are installed; update them? [y/N]") -notmatch '^\s*y') {
                Step '= plugins kept as installed'
                $todo = @()
            }
        }
        foreach ($plugin in $todo) {
            $before = & $version $plugin.Name
            $add = 'plugin --profile desktop add "' + $plugin.Spec + '" --registry=https://registry.npmmirror.com'
            $code = & $run $add
            $after = & $version $plugin.Name
            if (-not $code) {
                if (-not $before) { Step "= $($plugin.Name) $after (installed)" }
                elseif ($before -eq $after) { Step "= $($plugin.Name) $after (skip)" }
                else { Step "= $($plugin.Name) $before -> $after (upgraded)" }
                continue
            }
            if ($before) {
                Step "! $($plugin.Name) $before (upgrade failed, kept)"
                continue
            }
            $m = [regex]::Match((Get-Content -LiteralPath $errLog -Raw -EA SilentlyContinue), 'allow-version (?<plugin>\S+) --dsh-version (?<dsh>\S+) --accept-risk')
            if (-not $m.Success) {
                Write-Host "  ! $($plugin.Name) (install failed)" -ForegroundColor Red
                $failed += $plugin.Name
                continue
            }
            $spec = $m.Groups['plugin'].Value
            $ver = $m.Groups['dsh'].Value
            $code = & $run "plugin --profile desktop allow-version $spec --dsh-version $ver --accept-risk"
            if (-not $code) { $code = & $run $add }
            if ($code) {
                Write-Host "  ! $($plugin.Name) (install failed)" -ForegroundColor Red
                $failed += $plugin.Name
                continue
            }
            $after = & $version $plugin.Name
            Step "! $($plugin.Name) $after (installed, version exemption)"
        }
        Remove-Item -LiteralPath $outLog, $errLog -EA SilentlyContinue
        $pkg = Get-Content "$profile\package.json" -Raw | ConvertFrom-Json
        $pkg.dsh.profile.bundles = @($pkg.dsh.profile.bundles | Where-Object { $_ -ne '@copylee/dsh-office' })
        Write-Text "$profile\package.json" $pkg
        if ($failed) {
            Write-Host "`n  install failed: $($failed -join ', ')" -ForegroundColor Red
            Write-Host "  fix manually, then re-run this module`n" -ForegroundColor Red
        }
    }
}

defmod citepix 'CitePix: install and config' -Cat app {
    Step 'update CitePix settings' {
        $pics = "$Root\Pictures\vvv"
        $path = Join-Path $env:LOCALAPPDATA 'CitePix\CitePixData\config.json'
        New-Item $pics, (Split-Path $path) -ItemType Directory -Force | Out-Null
        $patch = @'
{
  "general": {
    "language": "zh-CN",
    "launchAtLogin": true
  },
  "appearance": {
    "mode": "dark"
  },
  "output": {
    "quickSaveDirectory": "__QUICKSAVE__"
  },
  "shortcuts": {
    "capture": "Ctrl+Alt+A"
  },
  "translation": {
    "profileId": "haidass-local",
    "sourceLanguage": "auto",
    "targetLanguage": "zh-en",
    "resourceId": "haidass-translate-143m",
    "resourceVersion": "a06db229-fp16-v1",
    "threads": 4
  }
}
'@
        $patch = $patch.Replace('__QUICKSAVE__', $pics.Replace('\', '\\'))
        $old = Get-Content -LiteralPath $path -Raw -EA SilentlyContinue | ConvertFrom-Json
        if (-not $old) { $old = [pscustomobject]@{ schemaVersion = 4 } }
        Write-Text $path (Merge-Json $old ($patch | ConvertFrom-Json))
    }
    if (-not (Get-Installed 'CitePix*')) {
        Step 'install CitePix (latest)' {
            $rel = Invoke-RestMethod 'https://gitee.com/api/v5/repos/mk-mo-sheng/CitePix-feedback/releases/latest'
            Curl-Get ($rel.assets | Where-Object name -like 'CitePix-Setup-*.exe').browser_download_url '/TASKS=desktopicon' -Inno -App 'CitePix*'
        }
    }
}

defmod listary 'Listary: install and config' -Cat app {
    Step 'update Listary preferences' {
        $path = Join-Path $env:APPDATA 'Listary\UserProfile\Settings\Preferences.json'
        New-Item (Split-Path $path) -ItemType Directory -Force | Out-Null
        $patch = @'
{
  "AppConfigs": {
    "TypeConfigs": {
      "Desktop": {
        "EnableMouseDoubleClick": false,
        "EnableMouseMiddleClick": false
      },
      "FileDialog": {
        "EnableMouseDoubleClick": false,
        "EnableMouseMiddleClick": false
      },
      "WindowsExplorer": {
        "EnableMouseDoubleClick": false,
        "EnableMouseMiddleClick": false
      }
    }
  },
  "Actions": {
    "Items": {
      "Updates": [
        {
          "Id": "afc47971-acaa-4731-bd26-0cd85109bee0",
          "UpdatedProperties": {
            "Hotkey": 1349,
            "Path": "eee",
            "Title": "使用 Emacs 编辑"
          }
        }
      ]
    }
  },
  "Settings": {
    "Listary5.SettingsImported": true,
    "Tutorial.ShowMainV3": false
  }
}
'@
        Write-Text $path (Merge-Json (Get-Content -LiteralPath $path -Raw -EA SilentlyContinue | ConvertFrom-Json) ($patch | ConvertFrom-Json))
    }
    if (-not (Get-Installed 'Listary*')) {
        Step 'install Listary V7 (latest)' {
            Curl-Get 'https://dl.listary.net/v7/Listary.exe' '/TASKS=desktopicon' -Inno -App 'Listary*'
        }
    }
    $icon = (Get-Installed 'Listary*').DisplayIcon
    if ($icon) {
        $icon = ($icon -split ',')[0].Trim('"')
        Reg -Echo 'HKCU:\Software\Microsoft\Windows\CurrentVersion\Run' 'Listary' ('"{0}" --startup' -f $icon)
    }
}

defmod localsend 'LocalSend: install and config' -Cat app {
    if (-not (Get-Installed 'LocalSend*')) { Win-Get LocalSend.LocalSend }

    Step 'update LocalSend settings' {
        $path = Join-Path $env:APPDATA 'LocalSend\settings.json'
        New-Item (Split-Path $path) -ItemType Directory -Force | Out-Null
        $patch = [pscustomobject]@{
            'flutter.ls_device_type'      = 'desktop'
            'flutter.ls_minimize_to_tray' = $true
            'flutter.ls_save_to_history'  = $true
            'flutter.ls_https'            = $true
            'flutter.ls_quick_save'       = 'paired'
        }
        $old = Get-Content -LiteralPath $path -Raw -EA SilentlyContinue | ConvertFrom-Json
        if (-not $old) { $old = [pscustomobject]@{ 'flutter.ls_version' = 4 } }
        Write-Text $path (Merge-Json $old $patch)
    }
}

defmod sandboxie 'Sandboxie-Plus: install and config' -Cat app {
    $app = Get-Installed 'Sandboxie-Plus*'
    if (-not $app) { Win-Get Sandboxie.Plus; $app = Get-Installed 'Sandboxie-Plus*' }
    $dir = if ($app -and $app.InstallLocation) { $app.InstallLocation } else { Join-Path $env:ProgramFiles 'Sandboxie-Plus' }
    $sbie = Join-Path $dir 'SbieIni.exe'
    $store = "$(Join-Path $Root 'Documents\Sandboxie')\%USER%\%SANDBOX%"

    if (-not $script:dry -and -not (Test-Path -LiteralPath $sbie)) {
        Step '! Sandboxie-Plus is not installed: configuration skipped'
        return
    }
    if (-not $script:dry -and (Get-Service SbieSvc -EA 0).Status -ne 'Running') {
        Step '! SbieSvc is not running: configuration skipped'
        return
    }

    Step 'GlobalSettings...' {
        & $sbie set GlobalSettings FileRootPath $store  # sandbox storage root
        & $sbie set GlobalSettings BlockNetworkFiles y  # block network shares
        & $sbie set GlobalSettings BoxNameTitle y       # show box name in window titles
        & $sbie set GlobalSettings DisableCustomTitleOpt y
        & $sbie set GlobalSettings DisableCustomTitleOpt 'badapp.exe,y'  # avoid render problem
        & $sbie set GlobalSettings RecoverFolder ('%Desktop%' -join "`n")  # recovery targets: desktop
        & $sbie set GlobalSettings AutoRecoverIgnore ('.part', '.crdownload', '.opdownload' -join "`n")  # skip partial downloads on auto recovery
        & $sbie set GlobalSettings DefaultBox Room      # default box
    }

    Step '[Room] 私密空间，数据保留下次再用' {
        & $sbie set Room BorderColor '#FF7800,ttl'  # blue border, only while title focused
        & $sbie set Room Enabled y                  # enable box
        & $sbie set Room UseFileDeleteV2 y          # file deletion scheme V2
        & $sbie set Room UseRegDeleteV2 y           # registry deletion scheme V2
        & $sbie set Room AutoDelete n               # always keep content after stop
        & $sbie set Room AutoRecover y              # auto-recover files in recovery folders
        & $sbie set Room NeverDelete y              # protect content from cleanup
        & $sbie set Room NeverRemove y              # protect box from removal
        & $sbie set Room ForceProcess ('WorkBuddy', 'DouBao' -join "`n")  # force these programs into this box
    }

    Step '[Once] 一次性，用完即清' {
        & $sbie set Once BorderColor '#00FFFF,ttl'  # yellow border, only while title focused
        & $sbie set Once Enabled y                  # enable box
        & $sbie set Once UseFileDeleteV2 y          # file deletion scheme V2
        & $sbie set Once UseRegDeleteV2 y           # registry deletion scheme V2
        & $sbie set Once AutoDelete y               # clear content when last process exits
        & $sbie set Once AutoRecover y              # auto-recover files in recovery folders
        & $sbie set Once FakeAdminRights y          # fake admin rights (no real elevation)
    }

    Step '[Trap] 断网、禁剪贴板、禁读文档' {
        & $sbie set Trap BorderColor '#0000FF,ttl'  # red border, only while title focused
        & $sbie set Trap Enabled y                  # enable box
        & $sbie set Trap UseFileDeleteV2 y          # file deletion scheme V2
        & $sbie set Trap UseRegDeleteV2 y           # registry deletion scheme V2
        & $sbie set Trap AutoDelete y               # clear content when last process exits
        & $sbie set Trap AutoRecover n              # no auto recovery
        & $sbie set Trap DropAdminRights y          # strip admin and power user groups
        & $sbie set Trap FakeAdminRights y          # fake admin rights (no real elevation)
        & $sbie set Trap OpenClipboard n            # block clipboard read/write
        & $sbie set Trap ClosedFilePath ('!<InternetAccess>,InternetAccessDevices', '%Personal%' -join "`n")  # block network devices and reading Documents
    }

    Step "= sandbox storage: $store"
    Step '! first launch still shows the Setup Wizard; AutoDelete/AutoRecover need SandMan running'
}

defmod panasonic 'install Panasonic PC Settings Utility' -Cat app {
    if (-not (Get-AppxPackage PanasonicCorporation.PanasonicPCSettingsUtility -EA 0)) {
        Step 'install Panasonic PC Settings Utility' {
            Win-Get 9N960X393MTV --source msstore
        }
    }
} -When {
    if ($sys.Vendor -notlike 'Panasonic*') { "not a Panasonic machine ($($sys.Vendor) $($sys.Model))" }
}

defmod mihomo 'mihomo: portable install and config' -Cat net {
    $dir  = "$AppDir\mihomo"
    $exe  = Join-Path $dir 'mihomo.exe'
    $conf = Join-Path $dir 'config.yaml'
    $curl = Join-Path $env:SystemRoot 'System32\curl.exe'
    $tar  = Join-Path $env:SystemRoot 'System32\tar.exe'
    $arch = if ($env:PROCESSOR_ARCHITECTURE -eq 'ARM64') { 'arm64' } else { 'amd64-compatible' }

    if (Test-Path -LiteralPath $exe) {
        Step "= mihomo already installed: $exe"
    } else {
        Step "install mihomo ($arch) -> $dir" {
            $head = & $curl -sSI 'https://github.com/MetaCubeX/mihomo/releases/latest'
            $tag  = ($head | Where-Object { $_ -match '^location:' } | Select-Object -First 1) `
                        -replace '.*/tag/', '' -replace '\s', ''
            if (-not $tag) { throw 'cannot resolve the latest mihomo release' }

            $zip = Join-Path $env:TEMP "mihomo-$tag.zip"
            New-Item $dir -ItemType Directory -Force | Out-Null
            Invoke-Curl "https://github.com/MetaCubeX/mihomo/releases/download/$tag/mihomo-windows-$arch-$tag.zip" $zip -Name 'mihomo'
            & $tar -xf $zip -C $dir
            if ($LASTEXITCODE) { throw "extract failed ($LASTEXITCODE): $zip" }
            Remove-Item $zip -Force -EA SilentlyContinue

            $found = Get-ChildItem $dir -Filter 'mihomo*.exe' -EA 0 | Select-Object -First 1
            if (-not $found) { throw "no mihomo exe under $dir after extraction" }
            if ($found.FullName -ne $exe) { Move-Item $found.FullName $exe -Force }
        }
    }

    Step 'geo data (GEOIP/GEOSITE rules need these)' {
        $base = 'https://github.com/MetaCubeX/meta-rules-dat/releases/download/latest'
        foreach ($f in 'Country.mmdb', 'geosite.dat') {
            $dst = Join-Path $dir $f
            if (Test-Path -LiteralPath $dst) { Step "= $f already present"; continue }
            Invoke-Curl "$base/$f" $dst -Name $f
        }
    }

    if (Test-Path -LiteralPath $conf) {
        Step "= config kept as is: $conf"
    } else {
        $sub = ''
        if (-not $script:dry) {
            $sub = (Read-Host 'mihomo subscription URL (blank = fill in later)').Trim()
        }
        if (-not $sub) { $sub = 'http://127.0.0.1:1/REPLACE-WITH-YOUR-SUBSCRIPTION' }

        Step "write $conf" {
            Write-Text $conf @"
# mihomo baseline -- written by win-post-inst.ps1
# subscription: replace proxy-providers.sub.url, then: mm reload
mixed-port: 7890
allow-lan: false
mode: rule
log-level: info
ipv6: false
unified-delay: true
tcp-concurrent: true

external-controller: 127.0.0.1:9090
secret: ""

profile:
  store-selected: true
  store-fake-ip: true

proxy-providers:
  sub:
    type: http
    url: "$sub"
    interval: 3600
    path: ./providers/sub.yaml
    health-check:
      enable: true
      url: http://www.gstatic.com/generate_204
      interval: 300

dns:
  enable: true
  ipv6: false
  listen: 0.0.0.0:1053
  enhanced-mode: fake-ip
  fake-ip-range: 198.18.0.1/16
  fake-ip-filter:
    - '*.lan'
    - '*.local'
    - '+.msftconnecttest.com'
    - '+.msftncsi.com'
  default-nameserver: [223.5.5.5, 119.29.29.29]
  nameserver: ['https://223.5.5.5/dns-query', 'https://doh.pub/dns-query']
  proxy-server-nameserver: [223.5.5.5, 119.29.29.29]
  nameserver-policy:
    'geosite:cn': [223.5.5.5, 119.29.29.29]

# TUN needs an elevated process; the logon task below runs it with /rl highest
tun:
  enable: true
  stack: mixed
  auto-route: true
  auto-detect-interface: true
  strict-route: false
  dns-hijack: [any:53]

# keep the habit from the v2ray setup: a port per policy
listeners:
  - { name: direct, type: mixed, port: 11181, listen: 127.0.0.1, proxy: DIRECT }
  - { name: proxy,  type: mixed, port: 11182, listen: 127.0.0.1, proxy: PROXY }
  - { name: rules,  type: mixed, port: 11183, listen: 127.0.0.1 }

proxy-groups:
  - name: PROXY
    type: select
    use: [sub]
    proxies: [AUTO, DIRECT]
  - name: AUTO
    type: url-test
    use: [sub]
    url: http://www.gstatic.com/generate_204
    interval: 300
    tolerance: 100

rules:
  - GEOIP,LAN,DIRECT,no-resolve
  - GEOIP,CN,DIRECT
  - MATCH,PROXY
"@
        }
    }

    Step "write $(Join-Path $dir 'mm.ps1')" {
        Write-Text (Join-Path $dir 'mm.ps1') @'
# mm.ps1 -- mihomo control, no GUI needed
param(
    [Parameter(Position = 0)][string]$Cmd = 'status',
    [Parameter(Position = 1, ValueFromRemainingArguments)][string[]]$Rest
)
$ErrorActionPreference = 'Stop'
$api = 'http://127.0.0.1:9090'
function Get-Api($p) { Invoke-RestMethod -Uri ($api + $p) -TimeoutSec 8 }
function Send($m, $p, $b) {
    $a = @{ Uri = ($api + $p); Method = $m; TimeoutSec = 8 }
    if ($b) { $a.Body = ($b | ConvertTo-Json -Compress); $a.ContentType = 'application/json' }
    Invoke-RestMethod @a
}
function Nodes {
    (Get-Api '/proxies').proxies.PSObject.Properties |
        Where-Object { $_.Value.type -notin 'Selector', 'URLTest', 'Fallback', 'Direct', 'Reject', 'Compatible', 'Pass', 'RejectDrop' } |
        ForEach-Object { $_.Name }
}
switch ($Cmd) {
    'status' {
        $c = Get-Api '/configs'
        'mode={0}  mixed-port={1}  tun={2}' -f $c.mode, $c.'mixed-port', $c.tun.enable
        (Get-Api '/proxies').proxies.PSObject.Properties |
            Where-Object { $_.Value.type -in 'Selector', 'URLTest', 'Fallback' } |
            ForEach-Object { '  {0}: {1} [{2}]' -f $_.Name, $_.Value.now, $_.Value.type }
    }
    'list' { Nodes | ForEach-Object { '  ' + $_ } }
    'use' {
        if ($Rest.Count -lt 2) { throw 'usage: mm use <group> <node>' }
        Send 'PUT' ('/proxies/' + [uri]::EscapeDataString($Rest[0])) @{ name = $Rest[1] } | Out-Null
        "switched $($Rest[0]) -> $($Rest[1])"
    }
    'mode' {
        if (-not $Rest) { throw 'usage: mm mode rule|global|direct' }
        Send 'PATCH' '/configs' @{ mode = $Rest[0] } | Out-Null
        "mode -> $($Rest[0])"
    }
    'test' {
        $names = if ($Rest) { $Rest } else { @(Nodes) }
        $u = [uri]::EscapeDataString('http://www.gstatic.com/generate_204')
        foreach ($n in $names) {
            $q = [uri]::EscapeDataString($n)
            try { $d = (Get-Api "/proxies/$q/delay?timeout=5000&url=$u").delay; '{0,-30} {1} ms' -f $n, $d }
            catch { '{0,-30} timeout' -f $n }
        }
    }
    'reload' {
        Send 'PUT' '/configs?force=true' @{ path = (Join-Path $PSScriptRoot 'config.yaml') } | Out-Null
        'reloaded'
    }
    'log' {
        & (Join-Path $PSScriptRoot 'mihomo.exe') -d $PSScriptRoot -f (Join-Path $PSScriptRoot 'config.yaml')
    }
    default { Get-Content $PSCommandPath | Select-Object -First 12 }
}
'@
    }

    Prepend-Path $dir

    Step 'register a logon task for TUN (created disabled)' {
        $cmd = '"{0}" -d "{1}" -f "{2}"' -f $exe, $dir, $conf
        & (Join-Path $env:SystemRoot 'System32\schtasks.exe') /create /f /tn 'mihomo' /tr $cmd /sc onlogon /rl highest | Out-Null
        & (Join-Path $env:SystemRoot 'System32\schtasks.exe') /change /tn 'mihomo' /disable | Out-Null
    }

    Step "= dir $dir"
    Step '! TUN needs elevation: run mihomo.exe from an elevated shell, or enable the logon task:'
    Step '    schtasks /change /tn mihomo /enable'
    Step '! replace the subscription URL in config.yaml first, otherwise the groups are empty'
}

defmod clash 'Clash Verge Rev: install and config' -Cat net {
    $curl = Join-Path $env:SystemRoot 'System32\curl.exe'
    $app  = Get-Installed 'Clash Verge*'

    if ($app) {
        Step "= Clash Verge already installed: $($app.DisplayName) $($app.DisplayVersion)"
    } else {
        Step 'install Clash Verge Rev (silent)' {
            $head = & $curl -sSI 'https://github.com/clash-verge-rev/clash-verge-rev/releases/latest'
            $tag  = ($head | Where-Object { $_ -match '^location:' } | Select-Object -First 1) `
                        -replace '.*/tag/', '' -replace '\s', ''
            if (-not $tag) { throw 'cannot resolve the latest Clash Verge Rev release' }
            $ver  = $tag.TrimStart('v')
            $arch = if ($env:PROCESSOR_ARCHITECTURE -eq 'ARM64') { 'arm64' } else { 'x64' }
            $url  = "https://github.com/clash-verge-rev/clash-verge-rev/releases/download/$tag/Clash.Verge_${ver}_${arch}-setup.exe"
            Curl-Get $url -Arguments '/S'
        }
        $app = Get-Installed 'Clash Verge*'
    }

    $dir = if ($app -and $app.InstallLocation) { $app.InstallLocation.TrimEnd('\') } else { '' }
    if (-not $dir -or -not (Test-Path -LiteralPath $dir)) {
        $cand = @("$env:LOCALAPPDATA\Programs\Clash Verge", "$env:ProgramFiles\Clash Verge",
                  "${env:ProgramFiles(x86)}\Clash Verge") | Where-Object { Test-Path -LiteralPath $_ } | Select-Object -First 1
        $dir = if ($cand) { $cand } else { "$env:LOCALAPPDATA\Programs\Clash Verge" }
    }

    if (-not $script:dry -and -not (Test-Path -LiteralPath (Join-Path $dir 'clash-verge.exe'))) {
        Step "! clash-verge.exe not found under $dir : service setup skipped"
        return
    }

    # TUN on Windows needs the helper service; this is the usual "TUN will not start" cause
    $svc = Get-ChildItem -LiteralPath $dir -Filter 'clash-verge-service.exe' -Recurse -EA 0 | Select-Object -First 1
    if (-not $svc) {
        Step '! clash-verge-service.exe not found: enable it once from the GUI (Settings -> Service Mode)'
    } else {
        $state = Get-Service 'clash-verge-service' -EA 0
        if ($state) {
            Step "= service clash-verge-service already installed ($($state.Status))"
        } else {
            Step 'install the Clash Verge service (TUN prerequisite)' {
                & $svc.FullName install
                if ($LASTEXITCODE) { Step "! service install returned $LASTEXITCODE : use Settings -> Service Mode instead" }
            }
        }
        Step 'start the Clash Verge service' {
            $svcObj = Get-Service 'clash-verge-service' -EA 0
            if ($svcObj -and $svcObj.Status -ne 'Running') { Start-Service 'clash-verge-service' -EA SilentlyContinue }
            $svcObj = Get-Service 'clash-verge-service' -EA 0
            if (-not $svcObj) { Step '! service is still missing: use Settings -> Service Mode' }
            elseif ($svcObj.StartType -ne 'Automatic') { Set-Service 'clash-verge-service' -StartupType Automatic }
        }
    }

    Step "= dir $dir"
    Step '= next: launch Clash Verge, import your subscription, then Settings -> TUN mode (stack: mixed)'
    Step '! do not run this and the mihomo module at the same time: both bind 7890/9090'
}

defmod acl 'takeown and drop stale SID ACEs' -Cat miscellaneous {
    if ((Get-CimInstance Win32_ComputerSystem -EA 0).PartOfDomain) {
        Step '! domain-joined: skip (a domain SID is not necessarily stale)'
        return
    }

    $answer = if ($script:dry) { '' } else { (Read-Host "`n  target drive or folder (blank = $(As-Dir $Root))").Trim().Trim('"') }
    if (-not $answer) { $answer = $Root }
    $target = As-Dir ([Environment]::ExpandEnvironmentVariables($answer).TrimEnd('\'))

    $item = Get-Item -LiteralPath $target -Force -ErrorAction SilentlyContinue
    if (-not $item -or $item.PSProvider.Name -ne 'FileSystem' -or -not $item.PSIsContainer) {
        Step "! not a folder: $target"
        return
    }
    if ($item.Attributes -band [System.IO.FileAttributes]::ReparsePoint) {
        Step "! refusing reparse point: $($item.FullName)"
        return
    }

    $full = $item.FullName
    if ($full -eq "$env:SystemDrive\" -or $full -eq $env:SystemRoot -or $full -like "$($env:SystemRoot)\*") {
        Step "! refusing system location: $full"
        return
    }
    if ($full -like "$($env:SystemDrive)\*") { Step '! system drive: be careful' }

    Step "takeown /F `"$full`" /R /D Y /SKIPSL" {
        $n = 0
        & takeown.exe /F $full /R /D Y /SKIPSL | ForEach-Object {
            $n++
            if (($n % 501) -eq 0) { Tick-Host "takeown: $n item(s)" }
        }
        Tick-Host "takeown: $n item(s)" -Done
        if ($LASTEXITCODE) { Step '! takeown reported errors (continuing)' }
    }

    Step "drop stale S-1-5-21-* ACEs under `"$full`"" {
        $sec  = [System.Security.AccessControl.AccessControlSections]::Access
        $mine = @([System.Security.Principal.WindowsIdentity]::GetCurrent().User.Value,
                  'S-1-5-18', 'S-1-5-32-544', 'S-1-5-32-545', 'S-1-5-11', 'S-1-5-4', 'S-1-1-0')
        $stat = [pscustomobject]@{ seen = 0; gone = 0; kept = 0; fail = 0; sids = @{}; errs = @() }

        @($item) + @(Get-ChildItem -LiteralPath $full -Recurse -Force -ErrorAction SilentlyContinue) | ForEach-Object {
            if ($_.Attributes -band [System.IO.FileAttributes]::ReparsePoint) { return }
            $stat.seen++
            if (($stat.seen % 201) -eq 0) {
                Tick-Host "scan: $($stat.seen) item(s), $($stat.gone) removed, $($stat.kept) kept, $($stat.fail) failed"
            }
            try {
                $acl = if ($_.PSIsContainer) { [System.IO.Directory]::GetAccessControl($_.FullName, $sec) }
                       else                  { [System.IO.File]::GetAccessControl($_.FullName, $sec) }
                # a live account resolves to MACHINE\User; only an orphan SID stays S-1-5-21-*
                $stale = @($acl.Access | Where-Object { -not $_.IsInherited -and $_.IdentityReference.Value -like 'S-1-5-21-*' })
                if (-not $stale.Count) { return }
                foreach ($ace in $stale) { $acl.RemoveAccessRuleSpecific($ace) }
                $ok = @($acl.Access | Where-Object {
                    $_.AccessControlType -eq 'Allow' -and
                    $mine -contains $_.IdentityReference.Translate([System.Security.Principal.SecurityIdentifier]).Value })
                if (-not $ok.Count) { $stat.kept++; return }   # the stale SID was the only access left
                if ($_.PSIsContainer) { [System.IO.Directory]::SetAccessControl($_.FullName, $acl) }
                else                  { [System.IO.File]::SetAccessControl($_.FullName, $acl) }
                $stat.gone += $stale.Count
                foreach ($ace in $stale) { $stat.sids[$ace.IdentityReference.Value] = 1 }
            } catch {
                $stat.fail++
                if ($stat.errs.Count -lt 3) { $stat.errs += "$($_.FullName): $($_.Exception.Message)" }
            }
        }
        Tick-Host "scan: $($stat.seen) item(s), $($stat.gone) stale ACE(s) removed, $($stat.kept) kept, $($stat.fail) failed" -Done

        if ($stat.sids.Count) { Step "= dropped SID(s): $($stat.sids.Keys -join ', ')" }
        if ($stat.kept) { Step "! $($stat.kept) item(s) left alone: the stale SID was their only access" }
        if ($stat.fail) {
            Step "! $($stat.fail) item(s) could not be updated"
            $stat.errs | ForEach-Object { Write-Host "      $_" -ForegroundColor DarkGray }
        }
    }
}

defmod vms 'toggle and config Hyper-V' -Cat miscellaneous {
    $vkey = 'HKLM:\SOFTWARE\Microsoft\Windows NT\CurrentVersion\Virtualization'
    $vms  = Join-Path $Root 'Documents\VirtualMachines'
    if (-not (Test-Path -LiteralPath $vms)) {
        Step "mkdir $vms" { New-Item -Path $vms -ItemType Directory -Force | Out-Null }
    }
    foreach ($name in 'DefaultExternalDataRoot', 'DefaultVirtualHardDiskPath') {
        if ((Get-ItemProperty -LiteralPath $vkey -Name $name -EA 0).$name -ne $vms) {
            Step "$name = $vms" { Reg $vkey $name $vms }
        }
    }

    $hv      = Get-FeatureState 'Microsoft-Hyper-V-All'
    $on      = $hv -match '^Enable'
    $pending = $hv -match 'Pending'
    $target  = if ($pending) { $on } else { -not $on }
    $turn    = if ($target) { 'on' } else { 'off' }
    $ask     = "`n  Hyper-V is $(if ($on) { 'on' } else { 'off' }); turn it ${turn}? [y/N]"

    if (-not $pending -and -not $script:dry -and $(Read-Host $ask; Write-Host) -notmatch '^\s*y') {
        Step '= left alone'
        return
    }
    if ($pending) { Step "= Hyper-V: $hv, reboot to apply" }

    if ($target -ne $on) {
        $dism = Join-Path $env:SystemRoot 'System32\Dism.exe'
        $verb = if ($target) { 'enable' } else { 'disable' }
        $more = if ($target) { '/all', '/norestart' } else { '/norestart', '/quiet' }
        Step "$dism /online /$verb-feature /featurename:Microsoft-Hyper-V-All" {
            & $dism /online "/$verb-feature" '/featurename:Microsoft-Hyper-V-All' @more
            if ($LASTEXITCODE -notin 0, 3010) { throw "dism could not $verb Microsoft-Hyper-V-All ($LASTEXITCODE)" }
        }
    }

    $lnk = Join-Path ([Environment]::GetFolderPath('Desktop')) 'Hyper-V.lnk'
    $exe = "$env:SystemRoot\System32\virtmgmt.msc"
    if (-not $target) {
        if (Test-Path -LiteralPath $lnk) { Step "remove desktop shortcut $lnk" { Remove-Item -LiteralPath $lnk -Force } }
    } elseif (-not (Test-Path -LiteralPath $lnk)) {
        Step "add desktop shortcut $lnk" {
            $s = (New-Object -ComObject WScript.Shell).CreateShortcut($lnk)
            $s.TargetPath   = $exe
            $s.IconLocation = "$exe,0"
            $s.Save()
        }
    } else {
        $s = (New-Object -ComObject WScript.Shell).CreateShortcut($lnk)
        if (($s.IconLocation -replace '"', '') -ne "$exe,0") {
            Step "set the icon of $lnk" { $s.IconLocation = "$exe,0"; $s.Save() }
        }
    }

    $want = if (-not $target) { 'off' } else { 'auto' }
    $cur  = 'auto'
    foreach ($line in (& bcdedit /enum '{current}' 2>$null)) { if ($line -match '^\s*hypervisorlaunchtype\s+(\w+)') { $cur = $Matches[1]; break } }
    if (-not ($cur -eq $want)) {
        Step "bcdedit /set hypervisorlaunchtype $want" {
            bcdedit /set hypervisorlaunchtype $want | Out-Null
            if ($LASTEXITCODE -notin 0, 3010) { throw "bcdedit could not set hypervisorlaunchtype $want ($LASTEXITCODE)" }
        }
    }
}

defmod wsl 'install or update WSL' -Cat miscellaneous {
    $conf    = Join-Path $env:USERPROFILE '.wslconfig'
    $swapDir = Join-Path $Root 'Documents\WSL2'
    if (-not (Test-Path -LiteralPath $swapDir)) {
        Step "mkdir $swapDir" { New-Item -Path $swapDir -ItemType Directory -Force | Out-Null }
    }
    $ini  = [ordered]@{}
    if (Test-Path -LiteralPath $conf) {
        $sec = ''
        foreach ($line in Get-Content -LiteralPath $conf) {
            $t = $line.Trim()
            if ($t -match '^\[(.+)\]$') { $sec = $Matches[1].ToLower(); if (-not $ini[$sec]) { $ini[$sec] = [ordered]@{} }; continue }
            if ($sec -and $t -match '^([^=#;]+)=(.*)$') { $ini[$sec][$Matches[1].Trim().ToLower()] = $Matches[2].Trim() }
        }
    }
    foreach ($sec in 'wsl2', 'experimental') { if (-not $ini[$sec]) { $ini[$sec] = [ordered]@{} } }
    $ini['wsl2']['swap']                      = '2GB'
    $ini['wsl2']['swapfile']                  = (Join-Path $swapDir 'swap.vhdx').Replace('\', '\\')
    $ini['wsl2']['localhostForwarding']       = 'true'
    $ini['experimental']['autoMemoryReclaim'] = 'gradual'
    $ram = [math]::Floor((Get-CimInstance Win32_ComputerSystem -EA 0).TotalPhysicalMemory / 1GB)
    if ($ram -ge 4) { $ini['wsl2']['memory'] = "$([math]::Floor($ram / 2))GB" }
    $text = @(foreach ($sec in $ini.Keys) { "[$sec]"; foreach ($k in $ini[$sec].Keys) { "$k=$($ini[$sec][$k])" } })
    $old  = if (Test-Path -LiteralPath $conf) { @(Get-Content -LiteralPath $conf) } else { @() }
    if (($old -join "`n") -ne ($text -join "`n")) {
        Step "write $conf" { Write-Text $conf $text }
    }

    if (-not (Get-Command wsl.exe -EA 0)) { Step '! wsl.exe not found'; return }
    $null = & wsl.exe --version 2>&1
    if ($LASTEXITCODE -eq 0) {
        Step 'wsl.exe --update' {
            wsl.exe --update
            if ($LASTEXITCODE -notin 0, 3010) { Step "! wsl.exe --update returned $LASTEXITCODE" }
        }
    } else {
        Step 'wsl.exe --install --no-distribution' {
            wsl.exe --install --no-distribution
            if ($LASTEXITCODE -notin 0, 3010) { Step "! wsl.exe --install returned $LASTEXITCODE" }
        }
    }
}

defmod clean 'clean: temp, caches, logs, dumps, updates, recycle bin' -Cat miscellaneous {
    $win = $env:SystemRoot
    $groups = [ordered]@{
        'temporary files' = @{ Paths = @("$env:TEMP\*", (Join-Path $env:SystemDrive 'Users\*\AppData\Local\Temp\*'), "$win\Temp\*", "$win\SystemTemp\*",
                                        "$win\ServiceProfiles\LocalService\AppData\Local\Temp\*", "$win\ServiceProfiles\NetworkService\AppData\Local\Temp\*",
                                        "$win\System32\config\systemprofile\AppData\Local\Temp\*"); Cut = 7 }
        'internet cache'  = @{ Paths = @("$env:LOCALAPPDATA\Microsoft\Windows\INetCache\*"); Cut = 7 }
        'shader cache'    = @{ Paths = @("$env:LOCALAPPDATA\D3DSCache\*", "$env:LOCALAPPDATA\NVIDIA\DXCache\*", "$env:LOCALAPPDATA\NVIDIA\GLCache\*",
                                        "$env:LOCALAPPDATA\AMD\DxCache\*", "$env:LOCALAPPDATA\AMD\GLCache\*") }
        'update cache'    = @{ Paths = @("$win\SoftwareDistribution\Download\*"); Services = 'wuauserv', 'bits' }
        'prefetch'        = @{ Paths = @("$win\Prefetch\*.pf") }
        'error reports'   = @{ Paths = @("$env:ProgramData\Microsoft\Windows\WER\*\*", "$env:LOCALAPPDATA\Microsoft\Windows\WER\*\*",
                                        (Join-Path $env:SystemDrive 'Users\*\AppData\Local\CrashDumps\*'),
                                        "$win\Minidump\*", "$win\MEMORY.DMP", "$win\LiveKernelReports\*") }
        'diagnostic data' = @{ Paths = @("$env:ProgramData\Microsoft\Diagnosis\*", "$env:ProgramData\Microsoft\Windows\DeviceMetadataCache\*",
                                        "$env:ProgramData\USOShared\Logs\*") }
        'setup logs'      = @{ Paths = @("$win\Panther\*", "$win\Logs\CBS\CbsPersist_*", "$win\Logs\DISM\*",
                                        "$win\Logs\WindowsUpdate\*", "$win\Logs\MoSetup\*"); Cut = 7 }
        'legacy web'      = @{ Paths = @("$win\Downloaded Program Files\*") }
        'font cache'      = @{ Paths = @("$win\ServiceProfiles\LocalService\AppData\Local\FontCache\*"); Services = 'FontCache'; Deep = $true }
    }

    foreach ($name in $groups.Keys) {
        $g   = $groups[$name]
        if ($g.Deep -and -not $Deep) { continue }
        $cut = if ($g.Cut) { (Get-Date).AddDays(-$g.Cut) } else { Get-Date }
        $was = @()
        if (-not $script:dry -and $g.Services) {
            foreach ($svc in $g.Services) {
                $s = Get-Service $svc -EA 0
                if ($s -and $s.Status -eq 'Running') { $was += $svc; Stop-Service $svc -Force -EA 0 }
            }
        }
        try {
            $items = @(foreach ($p in $g.Paths) {
                Get-ChildItem -Path $p -Force -EA 0 | Where-Object {
                    $_.LastWriteTime -lt $cut -and -not ($_.Attributes -band [IO.FileAttributes]::ReparsePoint)
                }
            })
            if ($items.Count) {
                $bytes = 0
                foreach ($item in $items) {
                    if ($item.PSIsContainer) { $bytes += (Get-ChildItem -LiteralPath $item.FullName -Recurse -File -Force -EA 0 | Measure-Object Length -Sum).Sum }
                    else { $bytes += $item.Length }
                }
                Step "delete $($items.Count) $name item(s), $([math]::Round($bytes / 1MB)) MB" {
                    $n = 0
                    foreach ($item in $items) {
                        try { Remove-Item -LiteralPath $item.FullName -Recurse -Force -ErrorAction Stop } catch { }
                        $n++
                        if (($n % 501) -eq 0) { Tick-Host "delete $name : $n/$($items.Count)" }
                    }
                    if ($items.Count -ge 501) { Tick-Host "delete $name : $($items.Count) item(s)" -Done }
                }
            }
        } finally {
            foreach ($svc in $was) { Start-Service $svc -EA 0 }
        }
    }

    $bin = 0
    try { $bin = @((New-Object -ComObject Shell.Application).NameSpace(0xA).Items()).Count } catch { }
    if ($bin) { Step "empty the recycle bin ($bin item(s))" { Clear-RecycleBin -Force -EA 0 } }

    if (Get-Command Get-DeliveryOptimizationStatus -EA 0) {
        $do = @(Get-DeliveryOptimizationStatus -EA 0 | Where-Object { $_.FileSizeInBytes })
        if ($do.Count) {
            $mb = [math]::Round((($do | Measure-Object FileSizeInBytes -Sum).Sum) / 1MB)
            Step "clear the Delivery Optimization cache, $mb MB" { Delete-DeliveryOptimizationCache -Force -EA 0 }
        }
    }

    if (-not $Deep) { return }

    $explorer = Join-Path $env:LOCALAPPDATA 'Microsoft\Windows\Explorer'
    $db = @(Get-ChildItem -LiteralPath $explorer -Force -EA 0 | Where-Object { $_.Name -match '^(icon|thumb)cache_' })
    if ($db.Count) {
        Step "restart Explorer and drop $($db.Count) icon/thumbnail cache file(s)" {
            Stop-Process -Name explorer -Force -EA 0
            Start-Sleep -Milliseconds 800
            try { Remove-Item -Path "$explorer\iconcache_*", "$explorer\thumbcache_*" -Force -ErrorAction Stop } catch { }
            if (-not (Get-Process explorer -EA 0)) { Start-Process explorer }
        }
    }

    foreach ($p in (Join-Path $env:SystemDrive 'Windows.old'), (Join-Path $env:SystemDrive '$Windows.~BT'),
                   (Join-Path $env:SystemDrive '$Windows.~WS'), (Join-Path $env:SystemDrive '$WinREAgent'),
                   (Join-Path $env:SystemDrive 'ESD'), (Join-Path $env:SystemDrive '$GetCurrent'),
                   (Join-Path $env:SystemDrive 'Windows10Upgrade'), (Join-Path $env:SystemRoot 'UpdateAssistant'),
                   (Join-Path $env:SystemRoot 'UpdateAssistantV2')) {
        if (-not (Test-Path -LiteralPath $p)) { continue }
        $mb = [math]::Round([double]((Get-ChildItem -LiteralPath $p -Recurse -File -Force -EA 0 | Measure-Object Length -Sum).Sum) / 1MB)
        Step "remove $p, $mb MB" {
            try { Remove-Item -LiteralPath $p -Recurse -Force -ErrorAction Stop } catch { }
        }
        if (-not $script:dry -and (Test-Path -LiteralPath $p)) { Step "! $p could not be removed completely" }
    }

    $browsers = @(
        (Join-Path $env:LOCALAPPDATA 'Microsoft\Edge\User Data'),
        (Join-Path $env:LOCALAPPDATA 'Google\Chrome\User Data'),
        (Join-Path $env:LOCALAPPDATA 'BraveSoftware\Brave-Browser\User Data'))
    $bcache = @(foreach ($b in $browsers) {
        foreach ($p in "$b\*\Cache", "$b\*\Code Cache", "$b\*\GPUCache", "$b\*\ShaderCache", "$b\*\GrShaderCache",
                       "$b\*\Service Worker\CacheStorage") {
            Get-ChildItem -Path $p -Force -EA 0
        }
    })
    if ($bcache.Count) {
        Step "clear $($bcache.Count) browser cache folder(s)" {
            foreach ($d in $bcache) { try { Remove-Item -LiteralPath $d.FullName -Recurse -Force -ErrorAction Stop } catch { } }
        }
    }

    foreach ($tool in @(@{ exe = 'pnpm'; args = @('store', 'prune') }, @{ exe = 'npm'; args = @('cache', 'clean', '--force') }, @{ exe = 'pip'; args = @('cache', 'purge') })) {
        if (-not (Get-Command $tool.exe -EA 0)) { continue }
        Step "$($tool.exe) $($tool.args -join ' ')" {
            & $tool.exe @($tool.args) 2>&1 | Out-Null
        }
    }
    $bash = Join-Path $Msys2Root 'usr\bin\bash.exe'
    if (Test-Path -LiteralPath $bash) { Step 'pacman -Sc (MSYS2)' { & $bash -lc 'pacman -Sc --noconfirm' | Out-Null } }

    $pending = (Test-Path (Join-Path $env:SystemRoot 'WinSxS\pending.xml')) -or
               (Test-Path 'HKLM:\SOFTWARE\Microsoft\Windows\CurrentVersion\Component Based Servicing\RebootPending') -or
               (Test-Path 'HKLM:\SOFTWARE\Microsoft\Windows\CurrentVersion\Component Based Servicing\PackagesPending') -or
               (Test-Path 'HKLM:\SOFTWARE\Microsoft\Windows\CurrentVersion\WindowsUpdate\Auto Update\RebootRequired')
    $dism = Join-Path $env:SystemRoot 'System32\Dism.exe'
    if ($pending) {
        Step '= component cleanup skipped: pending servicing operations, reboot first'
    } else {
        Step "$dism /online /cleanup-image /startcomponentcleanup" {
            & $dism /online /cleanup-image /startcomponentcleanup /quiet
            if ($LASTEXITCODE -eq 0x800F0806) { Step '! component cleanup skipped: pending operations, reboot first' }
            elseif ($LASTEXITCODE -notin 0, 3010) { Step "! component cleanup returned $LASTEXITCODE" }
        }
    }
}

# ---------------------------------------------------------------- dispatch

# Activation is decided once, before anything runs, from the state at start-up.
$script:plan   = $null
$script:groups = @()

function Get-Plan {
    if ($null -ne $script:plan) { return $script:plan }
    $script:plan = @(
        foreach ($id in $script:mods.Keys) {
            $m  = $script:mods[$id]
            $v  = if ($m.when) { & $m.when } else { $null }
            [pscustomobject]@{
                Num    = 0
                Id     = $id
                Desc   = $m.desc
                Cat    = @($m.cat)
                Active = (-not $v)
                Why    = $v
                Body   = $m.body
            }
        }
    )
    $script:groups = @('default') + @($script:plan | ForEach-Object { $_.Cat[0] } |
        Where-Object { $_ -ne 'default' } | Select-Object -Unique)
    $n = 0
    foreach ($g in $script:groups) {
        foreach ($p in $script:plan | Where-Object { $_.Active -and $_.Cat[0] -eq $g }) {
            $n++
            $p.Num = $n
        }
    }
    $script:plan
}

function Show-List {
    $plan = @(Get-Plan)
    Write-Host "`n  Windows $($sys.Version) $($sys.Release) (build $($sys.Build)): $($sys.Vendor) $($sys.Model)" -ForegroundColor DarkGray

    foreach ($g in $script:groups) {
        $items = @($plan | Where-Object { $_.Cat[0] -eq $g })
        if (-not $items) { continue }
        $hint = if ($g -eq 'default') { '  (enter = this group only)' } else { '' }
        Write-Host "`n  $g$hint" -ForegroundColor Cyan
        foreach ($p in $items) {
            if ($p.Active) {
                Write-Host ('   {0,2}) {1,-12} {2}' -f $p.Num, $p.Id, $p.Desc)
            } else {
                if ($p.Why -is [string]) {
                    Write-Host ('    -) {0,-12} {1}  [{2}]' -f $p.Id, $p.Desc, $p.Why) -ForegroundColor DarkGray
                }
            }
        }
    }

    $parts = foreach ($name in $cfg.Keys) { "-$name=$(As-Dir $cfg[$name])" }
    Write-Host "`n  $($parts -join '  ')" -ForegroundColor Green
}

function Show-Help {
    $flags = @($CfgSpec.Keys | ForEach-Object { "[$($CfgSpec[$_].Flag)]" }) -join ' '
    $lines = @(
        ''
        "win-post-inst.ps1 [module|category...] [-DryRun] $flags"
        ''
        '  module    a number, an id or a category name; "all" = every applicable module except miscellaneous'
        '  enter     no selection runs the "default" category only'
        '  menu      "2 8" = modules 2 and 8; "d 2 8" = dry-run them; h = help; q = quit'
        '  -DryRun   plan only, change nothing'
        '  -Deep     clean only: also old Windows installs, component cleanup, thumbnails, browser/dev caches'
        ''
    )
    $pad = ($CfgSpec.Keys | ForEach-Object { $CfgSpec[$_].Flag.Length } | Measure-Object -Maximum).Maximum + 1
    $fmt = '  {0,-' + $pad + '} {1} (saved default, else {2})'
    foreach ($name in $CfgSpec.Keys) {
        $rule = $CfgSpec[$name]
        $else = if ($rule.Default) { $rule.Default } else { "-$($rule.Follow)" }
        $lines += ($fmt -f $rule.Flag, $rule.Text, $else)
    }
    $lines += @(
        ''
        "  These are remembered in $CfgKey; a plain run reuses the last values"
        '  (explicit arguments still win and update them).'
        ''
        '  A module whose -When condition does not hold is skipped and listed with the'
        '  reason; the selection order never changes the run order.'
        ''
    )
    $lines | ForEach-Object { Write-Host $_ -ForegroundColor DarkGray }
}

# "1,9 sys default dev" -> plan entries; throws on anything unknown
function Select-Item($tokens) {
    $plan   = @(Get-Plan)
    $live   = @($plan | Where-Object Active | Sort-Object Num)
    $picked = @()
    foreach ($t in @($tokens) -split '[,;\s]+' | Where-Object { $_ }) {
        if ($t -eq 'all') { $picked += @($live | Where-Object { $_.Cat[0] -ne 'miscellaneous' }); continue }
        if ($t -match '^\d+$') {
            $i = [int]$t
            if ($i -lt 1 -or $i -gt $live.Count) { throw "no module $i (1..$($live.Count))" }
            $picked += $live[$i - 1]; continue
        }
        $hit = @($live | Where-Object Id -eq $t)
        if ($hit) { $picked += $hit; continue }
        $hit = @($live | Where-Object { $_.Cat -contains $t })
        if ($hit) { $picked += $hit; continue }
        $off = @($plan | Where-Object { -not $_.Active -and ($_.Id -eq $t -or $_.Cat -contains $t) })
        if ($off) {
            foreach ($p in $off) {
                if ($p.Why -is [string]) {
                    Write-Host "  skip $($p.Id): $($p.Why)" -ForegroundColor Yellow
                }
            }
            continue
        }
        throw "unknown module or category: $t"
    }
    @($plan | Where-Object { $picked -contains $_ })
}

if ($Help -or ($Modules -match '^(h|help|\?)$')) { Show-Help; Show-List; return }

$sel = @()
try {
    if ($Modules) {
        $sel = @(Select-Item $Modules)
        if (-not $sel) { Write-Host 'nothing selected: the chosen modules do not apply here' -ForegroundColor Yellow; return }
    }
    elseif ($DryRun) { $sel = @(Select-Item 'default') }
    else {
        while (-not $sel) {
            Show-List
            $pick = Read-Host "`nmodules (number/id/category or all; d = dry-run, h = help)"
            $tok  = @($pick -split '[,;\s]+' | Where-Object { $_ })
            if ($tok -contains 'q') { return }
            if ($tok -contains 'h' -or $tok -contains '?') { Show-Help; continue }
            if (@($tok | Where-Object { $_ -match '^d(ry)?$' }).Count) {
                $script:dry = $true
                $tok = @($tok | Where-Object { $_ -notmatch '^d(ry)?$' })
                Write-Host '  dry-run: nothing will be executed' -ForegroundColor Yellow
            }
            try { $sel = @(Select-Item $(if ($tok) { $tok } else { 'default' })) }
            catch { Write-Host $_.Exception.Message -ForegroundColor Red }
        }
    }
} catch {
    Write-Host $_.Exception.Message -ForegroundColor Red
    return
}

$ids = @($sel | ForEach-Object Id)

Initialize-Folders

if ($PcNameGiven -and $ids -notcontains 'rename') {
    Write-Host '-PcName ignored: rename not selected' -ForegroundColor Yellow
}

foreach ($p in $sel) {
    Step $(if ($script:dry) { "$($p.Id): $($p.Desc)" } else { $p.Desc })
    & $p.Body
}

if ($ids -contains 'explorer' -or $ids -contains 'folders') {
    Step 'restart Explorer'
    Step 'kill explorer.exe (Winlogon restarts it)' {
        Stop-Process -Name explorer -Force -EA SilentlyContinue
    }
}

if ($script:n -eq 0) { Write-Host "`nnothing to change." -ForegroundColor Green }
elseif ($script:dry) { Write-Host "`n$($script:n) change(s) planned." -ForegroundColor Yellow }
else                 { Write-Host "`n[done] $($script:n) change(s) applied." -ForegroundColor Green }

$applicable = @(Get-Plan | Where-Object Active | ForEach-Object Id)
$missing    = @($applicable | Where-Object { $ids -notcontains $_ })
if (-not $missing.Count) {
    Write-Host @"

Still manual:
  - Windows Update, then drivers (DeepSeek Harness)
  - use WinSet.exe to config sidebar of This PC
  - QQ / WeChat / Steam / https://win7games.com/#games
  - Reboot

"@ -ForegroundColor DarkGray
}
