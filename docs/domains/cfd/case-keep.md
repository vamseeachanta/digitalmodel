# Keep a small OpenFOAM case record

Preview the record before copying it. These commands leave the source alone.
Stop case writers first. Keep outputs private when the inputs are private.
Run both scripts from the repository root in a Python 3.11 or later environment
with `digitalmodel` and NumPy installed.

```sh
python scripts/cfd/case_keep.py keep cases/toy --dry-run
python scripts/cfd/case_keep.py keep cases/toy --output keeps/toy
python scripts/cfd/case_keep.py compare cases/toy copies/toy
```

Use a new destination outside the case. The preview
measures gzip output without writing files. Both modes print JSON with logical
bytes before and after, including `summary.json`. The copy keeps dictionaries
under `system` and `constant`, gzip logs and force, moment and coefficient tables
under `postProcessing`. Check `skipped_links` for missing inputs. The tool skips
link targets, meshes and surface geometry. A partial copy can remain after an
I/O error. Retry with a new destination.

The record cannot restart a solve. Review `could_go_bytes` by folder before
making any storage decision. It lists positive times, processor output,
`dynamicCode` and constant meshes. The tool never deletes files.

## Read the summary

The selected solver log supplies the version, count of `Time =` records and
last time. Each field shows its last initial and final residual pair at that
time. The main application log takes priority among logs with time steps.
The summary reads existing checkMesh results and falls back to the serial
mesh owner header for cells. Missing data stays empty or null.

For each force object, the latest numeric start and highest numbered file
supply two adjacent final windows of 100 samples each. Set `--window` and
`--limit-pct` to change the defaults. The drift is 100 times the magnitude of
the difference between window means divided by the older mean magnitude.
Use total force vectors in N from `force.dat` or add the force components in
[combined forces.dat records](https://cpp.openfoam.org/v12/forcesBase_8C_source.html#l00483).
Moment values are excluded from the drift. For an object with a force file,
a moment file in a newer start folder or with a later suffix in the same
folder marks a restart without its force history and gives `null`. An object
with only moment files contributes no history. A link or directory junction to
a folder, or a dangling link, at `postProcessing/<object>` or
`postProcessing/<region>/<object>` is not read and gives `null`, so a healthy
object beside it cannot pass the case.

The window must be a whole number of at least 1 and the limit a finite
percentage of at least 0. The Python API refuses booleans, masked values,
NaN, None, text, complex numbers and time values. With two samples per
window, synthetic x forces of 98, 102, 100 and 102 N give means of 100 and
101 N and drift of 1%.

Every evaluated history must meet the inclusive 1% limit. Any exceedance
gives `false`. Otherwise missing, short, ambiguous, invalid or zero-baseline
data gives `null`. If the latest force file has a malformed or truncated gzip
stream, the summary names that file and reports an invalid history. The
inventory continues with other cases without falling back to an older restart.
A `true` result checks mean drift only. It cannot establish
physical accuracy or rule out oscillations.

Screening result. Verify with a qualified engineer before use.

## Compare copies

The comparison reports `same`, `different` or `only-in-one` for each relative
file path. Equal-size pairs of the same type require matching SHA-256 hashes.
Links use their literal target text. Empty directories, dates and permissions
are outside the comparison. Read the JSON verdict even on exit code zero.

For a read-only Markdown inventory of every case under a root and a comparison
of two folders (a folder counts as a case when `system/controlDict` exists, or
when `system` is a link or directory junction beside `constant`; junctions
are never traversed), run the following on Linux. Save stdout outside the case tree.

```sh
ionice -c 3 nice -n 19 python scripts/reusable/case_keep.py cases cases/toy copies/toy
```

## Continual improvement

Extend format coverage as new solver releases supply repeatable examples.
