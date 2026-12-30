# Turning Circle Estimator

The turning-circle estimator is a preliminary first-order Nomoto workflow for
constant-speed, constant-rudder sensitivity studies. It integrates
`r_dot = (K * delta - r) / T`, then reports advance and transfer from the
interpolated 90 degree heading crossing and tactical diameter from the
interpolated 180 degree heading crossing.

This is not MMG and not a full MMG maneuvering model. The packaged typical-ship
YAML uses assumed Nomoto `K` and `T` values; it is not calibrated from sea-trial
or telemetry evidence.

The output may reference IMO turning-circle terminology and ABS/class context
for reader orientation, but it is not an IMO maneuvering compliance assessment
and it makes no ABS or class compliance conclusion.

## Output files

- `turning_circle_time_history.csv`
- `turning_circle_metrics.csv`
- `turning_circle_results.json`
- `turning_circle_provenance.json`
- `artifact_manifest.json`
- chart files for trajectory, yaw rate, heading, and metrics sensitivity

Pass the sweep result, a nonblank directory path and sequences of format
names to `write_turning_circle_results`. The table formats are `csv` and
`json`. The chart formats are `png` and `html`. An empty sequence skips
that group. The writer always exports provenance and the manifest.

Before opening any file, the writer checks each row against the complete
table header. Both tables require a nonblank text `case_id`. Metrics require
`metric_status` of `ok` or `warning`. Measurements must be finite real
numbers. For a missed heading crossing, a warning row keeps every column
and sets the crossing time and all corresponding distances to null.
The JSON table also requires `metadata` and a nonempty list of `cases`.
Each case records finite speeds in both units, rudder angle, duration,
time step and both Nomoto coefficients. Depth and draft must be finite
when supplied and can be null when unknown.

Sidecar names must be bare file names, so every output goes directly into
the output directory. Output paths must be distinct after resolving links
and comparing names without regard to case. The writer rejects trailing
spaces and periods in file and directory names even in an empty directory.

Existing destinations must be readable, writable regular files. The writer
checks access without truncating them, saves the previous files and stages
the entire export in the output directory. It replaces the manifest last.
If a replacement fails, the writer restores files already replaced and
removes files newly published by that run. This rollback requires continued
access to the directory and does not cover a process or power failure.

## Continual improvement

Keep the file preservation tests in step with changes to the sweep columns
and export formats.
