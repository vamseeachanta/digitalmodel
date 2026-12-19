# Solver queue

Drop one complete directory per job into an inbox. Linux validates it and publishes
it to `queue/pending/`. A licensed Windows poller claims it in `queue/running/`
before execution. Check `queue/completed/<id>/result.yaml` or
`queue/failed/<id>/result.yaml` on the `solver-queue` branch for the outcome.

**Use only trusted inputs.** With `--sync`, both inboxes publish accepted files to
the private Git remote named in the local settings. This repository is public,
so the pollers refuse its remote and any remote not marked private.
Restrict write access to the branch and shared directory. The validator checks
the file contract. It also refuses a text model that names an undeclared include
file or an external function. That check is a screen, not a sandbox: a binary
model can still reference local resources, so review models before submission.

## Hosts and settings

| Role | Runs | Needs |
| --- | --- | --- |
| Ingestion (Linux) | Validates and publishes bundles. Never runs a solver | Optional shared inbox |
| Orcina worker (Windows) | OrcaWave and OrcaFlex | OrcFxAPI and a license |
| ANSYS worker (Windows) | AQWA | `AQWA_PATH` and a license |

Host names, paths and the publication remote live in a local settings file, not in
Git. Copy [the example](../../config/solver-queue/hosts.example.yaml) outside the
repository on each host, fill it in and set `SOLVER_QUEUE_HOSTS` to its path for
the account that runs the poll. On Linux, set it at the top of the crontab.

The Git inbox is `queue/inbox/` relative to the digitalmodel checkout on
`solver-queue`. Publish the whole bundle in one Git commit, or place it in a
Linux poller's local inbox. For a filesystem drop, build a directory named
`.stage-<id>` inside the inbox, then rename it to `<id>` when complete. Leave it
unchanged after the rename. The next scheduled poll collects it. Both Linux
hosts can poll the share. An absent optional mount is logged and skipped.

## Submit a job

For example, put `job.yaml` and `hull.dat` in `queue/inbox/barge-01/`.
The directory name is the unique job ID. Use this minimal manifest for AQWA.

```yaml
solver: aqwa
input: hull.dat
```

Use lowercase ASCII letters, digits, hyphens and underscores for IDs (1–64
characters, starting with a letter or digit). Use plain filenames starting
with a letter or digit. List any supporting files in `attachments`, for example
`attachments: [mesh.gdf]`. Include every declared file and nothing else.
The [schema](../../config/solver-queue/job-schema.yaml) defines the accepted names and suffixes.
The optional `sha256` field maps file names to digests and catches a truncated
copy. The submission helper fills it in. Files must be nonempty and regular. Paths, links, duplicate names, extra
manifest fields and submission-supplied commands are rejected.

| Solver | Input suffix | Invocation | Required output |
| --- | --- | --- | --- |
| `orcawave` | .owd, .yml, .yaml | OrcFxAPI Diffraction, Calculate and SaveResults | `<stem>.owr`, 24-hour timeout |
| `orcaflex` | .dat, .yml, .yaml | OrcFxAPI Model, RunSimulation and SaveSimulation | `<stem>.sim`, 24-hour timeout |
| `aqwa` or `ansys-aqwa` | .dat | `Aqwa.exe /nowind <input-basename>` in the job directory, two-hour timeout | `<stem>.LIS` |

These commands create local inbox bundles and check them. The batch helper
uses each input stem as its ID. Use a new ID for every run.

```bash
scripts/solver/submit-job.sh barge-01 aqwa hull.dat
scripts/solver/submit-job.sh wave-01 orcawave wave.yml mesh.gdf
scripts/solver/submit-batch.sh orcaflex flex-01.dat flex-02.dat
python3 scripts/solver/validate_manifest.py queue/inbox/barge-01/job.yaml
```

## Configure polling once

Use Python 3.12 with PyYAML and Git on each host. Provision a trusted
`solver-queue` branch on the private remote, based on the reviewed code, and check it out on
each polling machine. The task account needs a Git identity and noninteractive
read/write access to that branch. Keep these checkouts free of staged files
and local commits. Review the local settings against the installation paths,
host names and licenses before enabling the schedule.
The default interval is five minutes.

### Linux cron

The rendered checkout is `<workspace>/digitalmodel`. Run from the repo root. For an existing crontab, save it and generate a
replacement. The renderer supersedes the previous inbox wrapper entry and
keeps unrelated tasks. Review the generated file before installing it.

```bash
backup=$(mktemp -d) &&
crontab -l > "$backup/before" &&
python3 scripts/solver/render_schedule.py "$(hostname -s)" --replace-cron \
  < "$backup/before" > "$backup/after"
diff -u "$backup/before" "$backup/after"
```

After checking the diff, install the rendered file.

```bash
crontab "$backup/after"
```

For a new crontab, render without `--replace-cron`. Cron must find Git and
Python on PATH. Set `SOLVER_PYTHON` in the crontab to select an interpreter.
For a local ingestion check, run `scripts/solver/ingest-inbox.sh` without
`--sync` in a test checkout. This moves files locally without contacting Git.

### Windows Task Scheduler

Install from the mapped repo root under the licensed account. Select the
Python environment with OrcFxAPI on the Orcina host. On the ANSYS host set
`AQWA_PATH` to the absolute path of the licensed `Aqwa.exe`. Ensure Git is on
the task account's PATH. Run these commands in PowerShell.

```powershell
.\scripts\solver\install-task.ps1
Get-ScheduledTask -TaskName DigitalmodelSolverQueue
```

The installer uses the computer name and the same schedule as Linux. It
registers a repeating task and skips overlapping starts. For unattended use
after sign-out, configure the task account for **Run whether user is logged on
or not** in Task Scheduler and verify license access in that session. The
equivalent Git Bash poll is `scripts/solver/process-queue.sh --sync`. No SSH
connection is needed.

## Recovery and results

- Inspect `queue/logs/poll.log` for each host. Invalid drops move to a unique
  directory under `quarantine/` beside the inbox, with the reason in the log.
  For already committed invalid bundles this is a local move. Remove the
  original on the submission branch and resubmit under a fresh ID.
  Pollers publish only accepted moves.
- A poll locks its checkout. Each synchronized move uses an isolated Git index
  and a fast-forward push. A competing update can reject a push. The next poll
  fetches the new tip. A rejected claim never starts a solver.
- The worker keeps raw results, logs and the local receipt in
  `queue/runs/<id>/`. Only the submitted bundle and a summary travel to the
  terminal Git directory. A failed result push retries from the receipt.
  If a worker stops mid-run with no receipt, the poll reports a stale claim one
  hour after the solver timeout and returns a nonzero status. Inspect that claim and its files
  before resubmitting under a new ID. Pollers never replay an ambiguous run.
- A completed job has a nonempty expected output. AQWA also requires a zero
  exit code and no recognized failure markers in the console log or listing.
  Engineering review of the output remains separate.
