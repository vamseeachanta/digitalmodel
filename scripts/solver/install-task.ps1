# Run once under the licensed Windows account with Git available on PATH.
param([string]$Python = (Get-Command python.exe -ErrorAction Stop).Source)
$ErrorActionPreference = "Stop"
$task = & $Python "$PSScriptRoot\render_schedule.py" $env:COMPUTERNAME | ConvertFrom-Json
if ($LASTEXITCODE -ne 0 -or !$task.directory) { throw "No Windows solver task for this computer" }
if ((Resolve-Path "$PSScriptRoot\..\..").Path -ne $task.directory) {
    throw "Run the installer from $($task.directory)"
}
$action = New-ScheduledTaskAction -Execute $Python -Argument $task.arguments -WorkingDirectory $task.directory
$trigger = New-ScheduledTaskTrigger -Once -At (Get-Date).AddMinutes(1) -RepetitionInterval (New-TimeSpan -Minutes $task.minutes)
$settings = New-ScheduledTaskSettingsSet -MultipleInstances IgnoreNew -StartWhenAvailable
Register-ScheduledTask -TaskName DigitalmodelSolverQueue -Action $action -Trigger $trigger -Settings $settings -Force
