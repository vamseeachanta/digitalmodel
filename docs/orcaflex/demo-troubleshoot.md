# Troubleshoot file opening in the OrcaFlex demo

Use a Windows 11 x64 workstation with [OrcaFlex Demo 12.0a](https://www.orcina.com/orcaflex/demo/)
already installed. It needs no licence key and opens only files signed by Orcina.
For a project `.dat` or `.sim`, record **not evaluated** and route the file to
licensed inspection. A signature refusal says nothing about model validity.
The [demo licence, §§1–3 and 5.1](https://www.orcina.com/wp-content/uploads/orcaflex/demo/DemoLicence.txt)
limits use to software evaluation.

## Check the viewer on Windows

1. Use the **OrcaFlex Demo** shortcut. Record the exact build from
   [Help → About](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Helpmenu.htm).
   Check the installed help if the build differs. Avoid double-clicking a file
   or running `OrcaFlex.exe <inputfile.dat>` on a shared machine. Either can
   launch the licensed application and claim a seat.
2. Extract Orcina's [E08 Lay table automation](https://www.orcina.com/resources/examples/?key=e)
   and [D02 Pull in analysis](https://www.orcina.com/resources/examples/?key=d)
   ZIPs into `E08` and `D02`. Keep each `.sig` beside its original file.
3. Use [File → Open](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Filemenu.htm).
   For `E08/basecase.dat`, check the model browser and inspect a line's data.
   For `D02/D02 Pull in analysis.sim`, also check the saved results and replay.
   If the simulation fails to open, try **File → Open data**. This reads
   only the model. Record a partial load if it works and keep the first error.

The [demo](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Demonstrationversion.htm)
can display saved statics. It cannot calculate statics, run time-domain
simulations, save, print, export or copy to the clipboard.

## Inspect several files from the command line

Open PowerShell in the parent of `E08` and `D02`. Use the folder shown in
the Demo shortcut's target. The
[filename argument](https://www.orcina.com/webhelp/OrcaFlex/Content/html/RunningOrcaFlex.htm)
opens the GUI. If the executable name differs or the file fails to open
automatically, use **File → Open**.

```powershell
$folder = Read-Host 'Full path to the folder containing OrcaFlexDemo64.exe'
$env:ORCAFLEX_DEMO = Join-Path $folder 'OrcaFlexDemo64.exe'
& $env:ORCAFLEX_DEMO (Resolve-Path -LiteralPath 'E08/basecase.dat').Path
```

For an attended batch, save this as `demo_queue.py` (Python 3.11+) and
run it in the same PowerShell session after closing the first viewer.
Inspect each dialog and close the viewer to advance. The script checks for
the companion file. Only OrcaFlex verifies the signature.

```python
import hashlib
import os
import subprocess
import sys
from pathlib import Path

demo = Path(os.getenv("ORCAFLEX_DEMO", ""))
if not (demo.is_absolute() and demo.is_file() and demo.name.lower() == "orcaflexdemo64.exe"):
    raise SystemExit("Check the 64-bit Demo shortcut target")
for name in sys.argv[1:]:
    path = Path(name).resolve()
    if path.suffix.lower() not in {".dat", ".sim"} or not path.is_file():
        print(path.name, "missing or unsupported input")
        continue
    if not path.with_suffix(path.suffix + ".sig").is_file():
        print(path.name, "missing signature file")
        continue
    with path.open("rb") as source:
        print(path.name, hashlib.file_digest(source, "sha256").hexdigest(), flush=True)
    subprocess.run([demo, path], check=True)
```

```powershell
python demo_queue.py "E08/basecase.dat" "D02/D02 Pull in analysis.sim"
```

An exit code cannot establish that the model opened. `/Batch` starts
calculations. Reserve [OrcFxAPI](https://www.orcina.com/webhelp/OrcFxAPI/Content/html/Pythonreference,Model.htm)
for licensed automation. For each file, create `model = OrcFxAPI.Model()`
and call `model.LoadData(path)` for data or `model.LoadSimulation(path)`
for a simulation with results.

## Diagnose the first symptom

| Symptom | Meaning and next check |
| --- | --- |
| Licence prompt at startup | Check the shortcut target. Close the licensed application and select Demo. |
| Missing or rejected signature | Extract the complete current example again. Stop for user-created files. |
| File missing or access denied | Check the quoted path, extraction folder and read access. |
| Missing time history or external function | Restore the example's [relative paths](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Relativepaths.htm) and supporting files. |
| Version warning or unreadable binary | Compare the [writer and reader versions](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Datafiles.htm) and check for an incomplete transfer. |
| No time histories | Check the open mode. A [static-state simulation](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Simulationfiles.htm) has no dynamic log. |

## Return the diagnostic to Linux

Return a text note through the case's private transfer channel. Include the
case ID, extension, SHA-256, observed build, open mode, outcome and first
message with names and paths removed. For GUI-only checks use PowerShell's
`Get-FileHash`. On Linux, match the digest before filing the note beside the
corresponding input.

```sh
sha256sum "E08/basecase.dat" "D02/D02 Pull in analysis.sim"
```

Keep demo observations out of the solver ledger and engineering results.
For generated inputs, the [Linux preflight](../domains/orcaflex/reference/input_preflight.md)
checks the source YAML only.

On 19 December 2026 both Orcina ZIPs passed CRC checks and contained the
listed files and their `.sig` companions. With the GUI launch intercepted
as in the [offline tests](../../tests/docs/test_orcaflex_demo_troubleshoot.py),
both queue digests matched `sha256sum`. Signature acceptance and native
loading remain unverified on Windows.
