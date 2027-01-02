# Multi-output generator destination audit (#2315)

At least six generators in the audited set could overwrite an input or one of
their own files. All six are now fixed:
`scripts/capabilities/build_wall_thickness_3d_page.py` (fixed in #5924), and
`scripts/capabilities/build_installation_forecast_page.py`,
`structural/jacket_topside/damaged_member_screen.py`, `pipelay/evidence.py`,
`marine_ops/fowt_quasi_static/report.py` and
`scripts/pipelay/generate_evidence_note.py` (all fixed in the #5924 follow-up).
The first version of this record named only the first. The second reader found
the forecast and jacket defects after merge, then reproduced the pipelay and
FOWT defects, and then the note generator's; earlier revisions of this record
had listed the last three as distinct by name or as covered by the pipelay
fix. All five predate #5924. The note generator's first fix (round 4) still
let a Windows name ending in a period or space, such as `screening.json.`,
reach the summary; round 5 closes that (see the follow-up). A seventh,
`report_pack/workflow.py`, is fixed in the second follow-up, and an eighth,
`wind/spread_report.py`, in the third. Eight is a lower bound: several rows below were
checked for name collisions only, not for a destination hard-linked to an input
(see "Not covered").

Base: `origin/main` at `1dd4606c` (23 Dec 2026). Issue:
[#2315](https://github.com/vamseeachanta/digitalmodel/issues/2315). Reference
fix: `scripts/maintenance/archive_candidates.py` (PR #2293).

## Defect class

A generator writes a primary file and derives a second file name from it, for
example a JSON sidecar from `output.with_suffix(".json")` or a detail file from
string replacement. The defect occurs when the derived name equals the primary
file, the input, or another output. The later write then silently replaces the
earlier one. A related defect is a link that records only a basename when the
linked file is in a different directory.

## Method

The audit used a text search of `src/` and `scripts/` (tests excluded) for
`with_suffix(`, `with_name(... stem ...)`, `os.path.splitext(`,
`.replace(".<ext>"`, `sidecar =`, `manifest_path =` and `detail... =`. Each
generator that writes more than one file was read at the derivation site. Calls
that only parse input names (for example `filename.replace('.csv', '')` before
`split`) are not output derivations and are excluded. ANSYS and OrcaFlex runners
were read but not changed (licensed solvers).

## Findings

| Generator | Derived destination | Disposition |
|---|---|---|
| `scripts/capabilities/build_wall_thickness_3d_page.py` | sidecar `output.with_suffix(".json")` | **Defect, fixed here.** `--output x.json` made the page its own sidecar. The page was written last, so the data file the page fetches was lost. `--output <dir>/wall-thickness-3d.html` beside the default `--source <dir>/wall-thickness-3d.json` overwrote the full study with the down-sampled payload. |
| `workflows/installation_seastate_report.py`, `installation_partial_report.py`, `installation_full_report.py`, `vessel_capability_report.py`, `vessel_capability_snapshot.py` | `output.with_suffix('.json')` | Checked before writing: existing or equal destinations are refused. Evidence links use `os.path.relpath` to the report folder. |
| `workflows/vessel_capability_postcampaign.py` | five `with_suffix` siblings of a required `.html` | Distinct by construction (each suffix differs from `.html` and from the others), and existing paths are refused. |
| `workflows/installation_event_audit.py`, `asset_integrity/mooring_chain_cli.py` | `.html` sibling of a required `.json` | Distinct by construction. Existing destinations are refused, so a destination hard-linked to the input is refused too. The mooring CLI also refuses a resolved-name collision with the input. |
| `structural/jacket_topside/damaged_member_screen.py` | `.html` sibling of a required `.json` | **Defect, fixed in the follow-up.** Existing outputs are replaced, and the input check compared resolved names only. A `result.html` or `result.json` hard-linked to the input YAML resolved to a different name, so the run replaced the YAML. `validate_output_paths` now compares the input, JSON and HTML by identity before either write. |
| `solvers/orcaflex/fixed_bottom_workflow.py` | `output.with_suffix(".json")` | Equal paths are refused; both files are created exclusively. |
| `subsea/catenary_riser/report.py`, `reporting/engine.py`, `visualization/reporting/exporters.py` | `.md` twin; `{stem}_*.json` | `digitalmodel._output_paths.validate_output_paths` runs before writing. |
| `report_pack/workflow.py` | `{stem}_report.*`, `{stem}_citations.json`, `{stem}_manifest.json` | **Defect, fixed in the second follow-up.** The output names are distinct from each other, but a CSV, content file or figure could be named as an output (or hard-linked to one) and was replaced; so was a config file hard-linked to an output. The router now compares the outputs with each other and with every file the pack reads, by name and identity, before the output folder is created (`tests/report_pack/test_report_pack_destinations.py`). |
| `pipelay/evidence.py` (`write_evidence_manifest`, called by the pipelay router) | `name + ".input.json"`, `name + ".manifest.json"` | **Defect, fixed in the follow-up.** The appended suffixes keep the names distinct, but not the files. The received config was written first, so an `.input.json` hard-linked to the summary replaced the summary; both digests then described the config and verification still passed. Through the router the summary was written first, so a summary hard-linked to earlier evidence replaced that file even after the writer's own check was added. `evidence_paths` now derives the summary, input and manifest paths and compares them by name and identity; the router calls it before the summary write, and the writer calls it again for direct callers. |
| `scripts/pipelay/generate_evidence_note.py` | `--output` note beside the YAML template it reads and the bundle under a fresh `--work-dir` (summary, input copy, manifest, `.tampered` copy) | **Defect, fixed in the follow-up.** The fresh work directory protects the bundle from earlier files, but the note is written last, after verification, to an unchecked `--output`. A note hard-linked to the template replaced the 1,443-byte YAML; a note named as the summary replaced the summary it had just verified. `main` now compares `--output` with the template and all four bundle paths, by name and identity, before the work directory is created, and again by identity after the bundle exists and before the note is written. Names are compared without the trailing periods and spaces that Windows trims, so `issued/screening.json.` no longer passes as a distinct name and then opens the summary on Windows. |
| `marine_ops/fowt_quasi_static/report.py` | `.manifest.json` sibling | **Defect, fixed in the follow-up.** Both output names are fixed and differ from the three inputs (2 YAML files and 1 Markdown file), but a destination hard-linked to an input was not refused: the write replaced the input, whose recorded digest then no longer matched it. Both destinations are now compared with each other and with all three inputs, by name and identity, before anything is read or written. |
| `scripts/capabilities/build_installation_forecast_page.py` | `.manifest.json` sibling | **Defect, fixed in the follow-up.** The manifest name never equals the page, but the payload, config and scan file are separate arguments, and any of them could be named `<page stem>.manifest.json` or be the page itself. The build then replaced that input, and the final check covered only the page. Both destinations are now compared with each other and with each input, by name and identity, before any read or write. |
| `wind/spread_report.py`, `wind/benchmark_report.py` | `.csv` and `.png` from fixed internal stems | **Defect in `spread_report`, fixed in the third follow-up.** The derived names are distinct from each other, but `--lookup-page` could be the spread page, an alias of it, or one of the run CSV files or figures under the spread page's `figures/` folder, and `--spread-page` could be the lookup CSV; the later write replaced the page. A page with a missing block also failed only after the other page was rewritten. `benchmark_report` writes its outputs one folder below the page, so only a hard or symbolic link to the page can collide. Both `write` functions now pass every destination to `validate_output_paths` before any write or folder creation, and `spread_report` renders both pages before writing either (`tests/wind/test_wind_report_destinations_2315.py`). |
| `scripts/hull_library/diagnose_form_brep.py` | `.step` and `.log` from internal `{name}.json` | Distinct by construction. |
| `scripts/maintenance/archive_candidates.py` | `.holds.json` detail | The reference fix already validates the destinations. |

Table 1. Multi-output generators audited and the disposition of each derived destination.

## Fix

`_require_distinct_destinations` runs in `main` before the source is read or any
file is written. It refuses a `.json` page and refuses any two of source, page
and sidecar that name the same file. Paths are compared after `resolve()` and
case-folding, and existing files are also compared with `samefile`, which
catches hard links. The default build
(`wall-thickness-3d.json` to `wall-thickness-3d-explorer.html` and
`wall-thickness-3d-explorer.json`) is unchanged.

## Tests

`tests/capabilities/test_wall_thickness_3d_page.py` adds:

- a refusal before any write for a page named after the study, the same name
  differing only in case, a `..` alias, and `.json` and `.JSON` pages. A digest
  of the whole fixture tree must be unchanged;
- a refusal when the sidecar destination is a hard link to the source;
- a sidecar that stays beside the page with a resolvable `fetch` link, and a
  source left byte-unchanged, for an extensionless page, a page inside a folder
  named `v1.2.html`, and a page in a different folder from the source.

The six refusal cases fail against the unfixed script and pass with the fix.
All 51 tests in the file pass on Python 3.12.

## Follow-up after the second reader's review

The first audit checked only whether a derived name could equal the page it
came from. It did not compare each derived destination with every input, and
it accepted a resolved-name comparison, or names that differ by construction,
as a full input check. All five fixes reuse
`digitalmodel._output_paths.validate_output_paths` (resolved, case-folded names,
plus `samefile` for existing files). None changes a default build.

- `build_installation_forecast_page.build` calls it once per input with the
  page, the manifest and that input. Inputs are not compared with each other.
  Earlier outputs at the same two names may still be replaced on regeneration.
- `damaged_member_screen.main` calls it with the input, the JSON and the HTML,
  before the YAML is read.
- `pipelay.evidence.evidence_paths` calls it with the summary, the input copy
  and the manifest. The pipelay router calls `evidence_paths` before the
  summary is written or its folder created, and `write_evidence_manifest`
  calls it again before the input copy is written. Earlier, distinct evidence
  files at the same names may still be replaced.
- `fowt_quasi_static.report.build_report` calls it with the HTML, the manifest
  and the three inputs, before any of them is read.
- `scripts/pipelay/generate_evidence_note.main` calls it with `--output`, the
  YAML template and the four bundle paths (the three from `evidence_paths` and
  the `.tampered` copy), before `build_note` creates the work directory,
  and again after `build_note` returns, before the note is written.

`validate_output_paths` itself now compares names case-folded and with
trailing periods and spaces removed from every segment, because Windows trims
them ([path normalization](https://learn.microsoft.com/en-us/dotnet/standard/io/file-path-formats#trim-characters))
while `Path.resolve` keeps them, and `samefile` cannot compare a file that does
not exist yet. Like case folding, this is applied on every filesystem, so two
POSIX names differing only by such an ending are refused as well. Every caller
of the helper gains the check.

Tests:

- `tests/contracts/test_installation_forecast_page.py` adds refusals for a
  payload, config or scan file named `forecast.manifest.json`, a case-only
  alias, a page that is the payload or the config, an extensionless page that is
  the scan file, a `..` alias, and three hard links (page to config, manifest
  to payload, manifest to scan file). Each refusal must leave every file in the
  folder byte-unchanged and create no page or manifest. A regeneration over an
  earlier page and manifest must still succeed.
- `tests/structural/jacket_topside/test_damaged_member_screen.py` adds a
  hard-linked `result.html` and a hard-linked `result.json`. The input bytes
  must be unchanged and the other output must not exist. A case-only alias of
  the input is also refused.
- `tests/pipelay/test_evidence_manifest.py` adds an `.input.json` and a
  `.manifest.json` hard-linked to the summary, and a manifest hard-linked to an
  earlier input copy, each through the writer directly. Through the router, it
  adds a summary hard-linked to an earlier `.input.json` or `.manifest.json`,
  and an earlier input copy hard-linked to the manifest beside a separate
  summary. Each refusal must leave every file in the folder byte-unchanged and
  create no other file. A regeneration over distinct earlier evidence must
  still verify.
- `tests/marine_ops/fowt_quasi_static/test_report.py` hard-links the HTML or the
  manifest to each of the three inputs in a temporary root (2 x 3 = 6 cases),
  with case validation and plotting stubbed. Each refusal must leave every file
  byte-unchanged and create no output.
- `tests/pipelay/test_evidence_note.py` runs the generator's `main` with a
  temporary repository root holding a copy of the template, and an `--output`
  that is a hard link to the template, a case-only `..` alias of it, or one of
  the four bundle paths (6 cases). Each refusal must leave the template
  byte-unchanged, create no work directory and write no other file. Round 5
  adds each of the four bundle names with a final period and with a final space
  (8 cases, no work directory created), and a destination that becomes a hard
  link to the summary only after `build_note` returns (the summary must still
  verify).
- `tests/test_output_paths.py` adds a file name and a folder name ending in
  `.`, ` `, `. ` and ` ..` (8 cases) and a guard that `report.json.md`,
  `report` and `...` stay distinct from `report.json`.

The 11 forecast refusals, 2 jacket hard-link refusals, 6 pipelay refusals
(3 direct, 3 through the router), 6 FOWT refusals and 6 note-generator
refusals (11 + 2 + 6 + 6 + 15 = 40 in all; the note generator's 15 are
6 from round 4, 8 Windows endings and 1 recheck) fail on the unfixed code and
pass with the fix. The 8 helper cases fail on the round 4 helper too. The 3 router refusals
failed against the first pipelay fix too, which checked only in the writer.

## Not covered

The audit searched for name derivation patterns. It did not cover generators
that take separate, independent destination arguments, which can collide only if
the caller supplies paths that identify one file: equal paths, or different
paths joined by a hard link, a symlink, a `..` segment or a case-only
difference. Those were not enumerated.

Rows that are distinct by construction were checked for name collisions, not
for a destination that already exists as a hard link to an input. Rows that
refuse existing destinations, or create files exclusively, are safe from that
case, and `scripts/hull_library/diagnose_form_brep.py` reads no input file
(synthetic profiles; the batch folder must be new). The following replace
existing destinations without comparing them with their inputs by identity, and
were not tested for it: the three `validate_output_paths` users
(`subsea/catenary_riser/report.py`, `reporting/engine.py`,
`visualization/reporting/exporters.py`), which compare outputs with each other
only. Any of them may share the defect, so the count of eight is a lower bound. The wind
generators read the source register shipped with the package; it is not
compared with their destinations.
