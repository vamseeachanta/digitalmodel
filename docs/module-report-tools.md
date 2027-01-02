# Maintaining module reports

Run `python scripts/reusable/module_report_tools.py COMMAND INPUT` from the
repository root in the project test environment. Use a trusted checkout.
The tool executes existing Python builders in a temporary copy. This isolates
their files but does not sandbox Python. The tool neither fetches history nor
updates the checkout's refs. Use a current local `origin/main` for revision work.

Use `--dry` to review a unified diff before editing files. Review the input
and the resulting diff. No command approves a finding, waiver or value.
Builder edits require a module report with the standard five files, a
SHA-256 manifest and a builder accepting `--output-dir`. Existing scratch
arguments are supplied separately. Any change to the calculation file
stops the rebuild. Handle changed calculations under separate review.
Replay accepts nonempty trusted Python source text and an optional list or
tuple of existing repository file paths with exact spelling. It runs the
proposed UTF-8 builder in the temporary checkout with the module's usual
relative `--output-dir`. Replay compares file paths and SHA-256 digests
across that checkout before and after the run. The copy must be free of
symlinks. Every input, including the builder, must keep its original bytes
and path. The only new files allowed are the five report artifacts in the
module directory. Replay then runs the builder a second time with the
committed five artifacts already in the module directory, as a documented
rebuild does. Afterward the checkout must hold exactly the clean run's files
with the same bytes: the five artifacts match the clean run, and no input
changes and no file is added or removed anywhere. Replay checks the manifest
against those artifacts and the original input digests.

## Append a revision

`append-revision revision.yml` supports builders with top-level `CHANGES`
and `SOURCES` lists. Supply a calendar date in `YYYY-MM-DD` form, approved
text and nonempty lists of finding identifiers and source paths. The date
must be at least the latest merged revision date. The report cannot cite
its own generated files as evidence. The command checks both existing and
proposed sources before replay. This example illustrates the format only.

```yaml
module: thermal
date: 2026-12-27
change: "F1 evidence reference checked against the package README."
findings: [F1]
sources: [src/digitalmodel/thermal/README.md]
```

The command reads the merged history from `origin/main` using a forward-slash
Git path. Positive integer revision positions start at A and roll over from
Z to AA. A divergent local history stops the command. The rebuilt history
must agree with the visible table and embedded JSON.

## Generate regression tests

`revision-tests report_revisions.yaml` writes Python to stdout. Save it as
a new test module and run pytest on it. Each function must exist in a bound
reporting test and accept the full result mapping. Dotted paths can include
zero-based list indices. Only the negative test uses the replacement.

```yaml
module: floating_wind
revisions:
  - revision: U
    assertion: assert_revision_u
    path: natural.periods_s.pitch
    replacement: -1
    markers: ["[H28]", "<td>U</td>"]
```

## Draw a chart

`svg chart.yaml` prints inline SVG. Each series selects a list of result rows.
The axis fields select values within each row. Supply the units as recorded.
The tool does no unit conversion or extrapolation. Use `linear` or `log`.
Each axis needs two increasing finite limits, both positive for `log`.
SVG endpoints must be finite. Each series needs at least two rows with both
coordinates present. Coordinates and reference values must be finite and
within the inclusive limits. Python and NumPy real numbers are accepted.
Booleans, masked values, time values, complex numbers, nulls and text are
invalid numeric inputs. The YAML loader rejects colon-separated numbers
such as `1:30` and `1:30.5` before conversion. Quoting them produces text,
which also fails numeric validation.

```yaml
module: thermal
title: Rack air load
x: {limits: [0, 1], scale: linear, label: Liquid fraction, unit: "1"}
y: {limits: [0, 100], scale: linear, label: Air load, unit: kW}
series:
  - {path: liquid_sweep, x: liquid_fraction, y: rack_air_kw, label: Rack}
references:
  - {axis: y, value: 0, label: Zero load}
```

## Insert refusal tables

`refusal-tables refusal_tables.yaml` inserts each table before a unique
HTML anchor in a builder with a `page` f-string and `esc = html.escape`.
Use a fresh table id. The rows come from the named refusal mapping on
every rebuild. Captions and recorded messages are escaped.

```yaml
module: geotechnical
tables:
  - id: slope-evidence
    path: slope_profile.refusals
    findings: [F49, F50, F51]
    caption: Slope profile refusals
    before: '<h2 id="s6">'
```

## Verify HTML ownership

```sh
python scripts/reusable/module_report_tools.py ownership docs/reports/modules/thermal/manifest.json --dry
```

Use the current module manifest or supply `report.yaml` with the builder,
module directory and reporting test. Both forms require a complete report
and execute its trusted builder in a temporary copy, even with `--dry`.
The YAML builder must match the module manifest. Use exact repository
spellings with forward slashes. The tool checks the standard builder layout.
Inside a function, assign a dictionary literal to `outputs` alone, with
one entry each for `index.html`, `results.json`, `changes.json` and `README.md`.
Immediately follow it with the direct write loop.

```python
for name, text in outputs.items():
    (output_dir / name).write_text(text, encoding="utf-8", newline="\n")
```

Only that loop may write to `output_dir / name`. Write `manifest.json`
separately. Aliases, changes to the mapping, extra filenames, indirect
writers and assignments to the filename inside the loop stop the command.
An extra file anywhere in the replayed checkout stops registration. This
includes a copy of `index.html` written through the builder's `ROOT` even
when the direct loop writes only the declared files, and a backup such as
`previous.html` made only when `index.html` already exists. Review other layouts
manually.

A successful check with no diff preserves an existing entry. The repository
registry validator runs before writing.

```yaml
builder: scripts/reports/build_power_module_report.py
output_dir: docs/reports/modules/power
test: tests/reporting/test_power_module_report.py
```

## Rebind a reviewed commit

`rebind docs/reports/modules/ovality/manifest.json --dry` searches the
ancestors of `origin/main` newest first in topological order. The candidate
must contain all recorded package bytes together. For kit reports the
search matches every input in `SPEC.sources`, including documents, examples
and package tests. The kit adds the reporting test and shared style files
separately. Those files are checked during replay. A missing match stops
the edit. A bound reporting test may check the reviewed commit only
through the kit's
`check_reviewed_revision`. A test that pins the old SHA or checks the
revision independently stops the edit. This includes ovality's F1 source
exceptions, the survey QA baseline and the separate history check in
added resistance. Use
`rebind docs/reports/modules/on_bottom_stability/manifest.json --dry`
to try the matching-tree search on a supported report.

## Change a bound source under a kept review

A pull request that changes a bound source of a byte-checked report keeps the
reviewed main commit, because the new bytes are on no main commit yet. Declare
each changed path with its SHA-256 at that commit, copied from the manifest on
main, in `review_baseline`: `SPEC` for kit builders, `REVIEW_BASELINE` for the
jacket and subsea pipeline builders, or the configuration YAML. A path new
since the review takes `None` (YAML `null`). Structural analysis keeps its
reviewed package digests in `REVIEWED_PACKAGE_DIGESTS` and subsea trees and
connectors in `REVIEWED_TREE_DIGESTS`; a changed path keeps its entry there.
The capping stack and parachute builders have no such declaration yet, so a
change to their sources still needs a separate review (#9912). For package reports the
gate checks only the `src/` part of the record. Rebuild. The manifest then records
`reviewed_sources` and lists the paths in `changed_since_review`. The PR gate
checks the reviewed digests at the commit and accepts a listed path only when
the same change modifies it. After the squash merge, rebind to the squash
commit, remove the declaration and rebuild.

## Review a digest patch

`refresh-digests changed-files.json` always writes a patch to stdout.
Use a JSON list such as `["src/digitalmodel/thermal/natick.py"]`. Each entry
must be text naming an existing repository file with forward slashes.
Every directory and filename must match the case on disk, even on a
case-insensitive filesystem. A mismatched spelling, symlink, number,
boolean, null or backslash path stops the command. The tool
checks each affected report before emitting any patch. It accepts only
matching source hashes, register entries and their corresponding artifact
hashes. Paths and manifest keys use forward slashes on every platform. For a
report with a reviewed commit, each changed bound source must have the same
bytes at that commit. Otherwise use `rebind` or a separate review. A changed
reviewed commit, calculation, history or prose requires separate review.
An empty patch means no updates were needed.

## Continual improvement

Keep native Windows replay and patch application in the cross-platform
test plan as new builder layouts are introduced.
