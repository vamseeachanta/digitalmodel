# Long jobs on a Windows host over SSH

`scripts/solver/dispatch-run.ps1` starts a command on a Windows host through Task Scheduler, so that the job outlives
the SSH session. Use it for a one-off licensed run. For a job that fits the input contract, use the
[solver queue](../solver/README.md). For Linux hosts, see [detached commands over SSH](ssh-detached-launch.md).

## Why a scheduled task

- Windows OpenSSH ends every descendant process when the session closes. A hidden `Start-Process` returns a process
  number and is gone afterwards.
- An SSH public-key logon was observed to fail a FlexNet licence checkout that the same account completes from a
  scheduled task. If a solver reports no licence over plain SSH, try it through this script before changing the server.

## Use

Every action prints one JSON object.

```sh
R="powershell -NoProfile -ExecutionPolicy Bypass -File C:/path/to/digitalmodel/scripts/solver/dispatch-run.ps1"
ssh "$REMOTE_TARGET" "$R -Action submit -JobId barge-01 -Shell cmd -WorkDir C:/jobs/barge-01 -Command run.bat"
ssh "$REMOTE_TARGET" "$R -Action status -JobId barge-01"
ssh "$REMOTE_TARGET" "$R -Action logs -JobId barge-01 -Tail 80"
ssh "$REMOTE_TARGET" "$R -Action cleanup -JobId barge-01"
```

- Write script paths with forward slashes: a remote shell can consume backslashes.
- Put a command that contains quotes in a batch file and submit the file.
- `state: finished` with `exit_code` is the job result. `task_last_result` describes the task launch.
- An exit code of 0 does not prove a converged solution. Check the solver's own output.
- `cancel` ends the task; the state keeps its last recorded value.
- `cleanup` deletes the logs. Copy them first.
- The task runs as the submitting account without elevation.

## Licence check

A licence file line `SERVER <host> ANY` does not name a port. Query each port in use with the vendor's `lmutil lmstat`
before you conclude that no licence is free.

## Status

The script ran on a licensed Windows host before it moved here. Its task folder and state directory were renamed in the
move, and no automated test covers it: the repository's checks run on Linux.
