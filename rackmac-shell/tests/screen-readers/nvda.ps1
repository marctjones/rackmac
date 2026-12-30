# NVDA reads Rackmac (rackmac #967), on a machine whose desktop nobody uses:   rackmac-shell/tests/screen-readers/nvda.ps1 OUT [document ...]
# The documents are those of steps.rkt. As Rally's rally-tests/screen-readers/nvda.ps1, which has this for a window of its own.
# A portable copy of NV Access's own release, checked by its hash, that makes no sound and changes nothing of the system.
param([string]$out, [Parameter(ValueFromRemainingArguments)][string[]]$documents)
$ErrorActionPreference = 'Stop'
if ($env:GITHUB_ACTIONS -ne 'true') { throw 'This takes the keyboard and the desktop, so it runs on GitHub''s machines only.' }
if (-not $documents) { $documents = 'note', 'word', 'sheet', 'slides', 'pdf', 'settings', 'permission', 'picture' }
$here = $PSScriptRoot
$work = Join-Path $env:RUNNER_TEMP 'nvda'
New-Item -ItemType Directory -Force $work | Out-Null
$setup = Join-Path $work 'nvda.exe'
Invoke-WebRequest 'https://github.com/nvaccess/nvda/releases/download/release-2026.3.3/nvda_2026.3.3.exe' -OutFile $setup
if ((Get-FileHash $setup).Hash -ne '30825468FF67AFA161C7BE0BA28560FAA5A93A16A99F7E374A0F966612AEEB8E') { throw 'NVDA is not the file that was expected' }
$portable = Join-Path $work 'portable'
$making = Start-Process $setup -ArgumentList '--create-portable-silent', "--portable-path=$portable" -PassThru
foreach ($i in 1..90) { if ($making.HasExited) { break }; Start-Sleep 1 }
"portable copy: exited $($making.HasExited) $($making.ExitCode)"
Get-ChildItem $portable | Select-Object -First 12 -ExpandProperty Name
New-Item -ItemType Directory -Force "$portable\userConfig" | Out-Null
@'
[general]
	showWelcomeDialogAtStartup = False
	askToExit = False
	playStartAndExitSounds = False
[update]
	autoCheck = False
	startupNotification = False
	askedAllowUsageStats = True
[speech]
	synth = silence
[braille]
	display = noBraille
'@ | Set-Content -Encoding utf8NoBOM "$portable\userConfig\nvda.ini"
$log = Join-Path $work 'heard.log'
Start-Process "$portable\nvda.exe" -ArgumentList '-l', '12', '-f', $log
foreach ($i in 1..60) { if ((Test-Path $log) -and (Select-String -Quiet 'NVDA initialized' $log)) { break }; Start-Sleep 1 }
$env:RACKMAC_TEST_PERSON = Join-Path $work 'person'
New-Item -ItemType Directory -Force $env:RACKMAC_TEST_PERSON | Out-Null
foreach ($document in $documents) { racket "$here\rackmac.rkt" nvda $log $out $document }
Copy-Item $log "$out.log"
Start-Process "$portable\nvda.exe" -ArgumentList '-q'
