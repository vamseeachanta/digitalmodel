# CFD study archive: index, retention and restore test

**Answer.** `digitalmodel.solvers.openfoam.study_archive` keeps an index of finished CFD runs, applies the retention rule and checks a restored run against its record (issue #4837). `scripts/cfd/restore_case.sh` rebuilds one archived run from its template and archive and compares it with its index row. The tools run on synthetic and committed records only. **The done-condition is not met:** no archived study has been restored on another machine class, because that needs an OpenFOAM v2606 host and the archived `results.tar.zst`, which is on the results store, not in this repository.

## 1. Index row

One JSON Lines row per finished run folder written by `rerun_case.sh`, appended to `study-index.jsonl` at the study's store root:

| Field | Source |
|---|---|
| `study`, `run` | given; the run name is the folder name |
| `case_yaml` | name and SHA-256 of the case YAML when one is given, else "none: run from a case template" |
| `template` | template path from the manifest; SHA-256 of `template-md5.txt` (lines reduced to `<md5>  <path>`, sorted by path); number of listed files |
| `openfoam` | `WM_PROJECT_VERSION`, solver `Build:` line and `Arch:` line from the manifest |
| `machine_class` | given: A, B, C or D of [rerun rules](rerun-rules.md) Table 2. The host name in the manifest is not copied |
| `decomposition` | method and ranks from the manifest; partition and mesh SHA-256 from `decomposition-record.json` when the run folder holds one, else "not recorded" |
| `mesh_cells`, `wall_s` | manifest |
| `result_summary` | force mean, half-range % and drift % per component over the final window; y+ per patch; final initial residuals |
| `quoted` | given: the run's numbers are quoted in a report |
| `archive` | folder path relative to the store root; bytes and SHA-256 of every archived file; SHA-256 of that file list as canonical JSON |

Table 1. Index row fields.

A run whose `Allrun` did not return 0 is refused. A second row for the same study and run is refused: rows are never replaced.

## 2. Retention rule

| Kept | Files | Runs |
|---|---|---|
| Inputs | `template-md5.txt`, `decomposition-record.json`, `case.yaml`; `system/` and the physical-property dictionaries inside `results.tar.zst` | all |
| Logs | `log.*` inside `results.tar.zst` | all |
| Reduced data | `manifest.json`, `summary.json`, `forces.csv.gz`, `postProcessing/` inside `results.tar.zst` | all |
| Final fields | `final.tar.zst` (mesh and final time) | quoted runs only |
| Meshes | not kept: the template's `Allrun` rebuilds them from the inputs | none |

Table 2. Retention rule.

`study_archive retention` lists the action for every file. It deletes `final.tar.zst` of an unquoted run only with `--apply`, and only when the file still matches its indexed SHA-256. A file the rule does not name, or final fields that differ from the indexed copy, are kept and reported. `verify` treats final fields missing from an unquoted run as the rule at work, not a defect.

## 3. Restore test

`restore_case.sh`:

1. checks every archived file against the index row;
2. copies the template and checks each file listed in `template-md5.txt`; any difference refuses the restore before a run;
3. lays the archived `system/` and physical-property dictionaries over the copy, so end time, write policy, function objects and decomposition are the archived ones;
4. runs `rerun_case.sh` pinned to the archived OpenFOAM version, with the archived rank count unless `--np` is given;
5. runs `study_archive compare`, which writes `restore-comparison.json`.

`compare` reports agreement only when all of these hold:

- `Allrun` returned 0;
- the OpenFOAM version and build string equal the archived ones;
- the mesh cell count equals the archived count;
- the named result lies within the stated run-to-run spread;
- the machine class differs from the archived one (`--same-class-ok` lifts this for a trial).

The spread is a required input with its source (`--spread-pct`, `--spread-source`). No default is set, because the spread per case class has not been measured ([decomposition record](decomposition-record.md), "Not verified"). Rank count and partition hash are reported, not required: a different machine class may need a different rank count, which is one source of the spread.

```sh
S=<results store>/dtchull
python3 -I src/digitalmodel/solvers/openfoam/study_archive.py index "$S/dtchull-np16" \
  --index "$S/study-index.jsonl" --archive-root "$S" --study dtchull --machine-class C --quoted
scripts/cfd/restore_case.sh --archive "$S/dtchull-np16" \
  --case "$FOAM_TUTORIALS/multiphase/interFoam/RAS/DTCHull" --out <scratch results> \
  --index "$S/study-index.jsonl" --study dtchull --machine-class B \
  --quantity forces.components.total_x.mean --spread-pct <p> --spread-source "<where p comes from>"
```

The module uses the standard library only and runs by path where digitalmodel is not installed.

## 4. Not verified

- No archived study has been restored. The first candidate is the DTCHull benchmark ([record](benchmarks/dtchull/README.md)), class C, 845 539 cells, R_T 31.74 N, whose `results.tar.zst` and `final.tar.zst` are on the results store. A restore on a class B host would meet the issue's done-condition, given a stated spread.
- `template-md5.txt` lists files one level deep (`system/*`, `constant/*`, `0.orig/*`). Sub-folders such as `constant/triSurface`, which hold the hull geometry, are not listed, so the restore does not check them.
- `rerun_case.sh` does not write `decomposition-record.json` yet (issue #4832), so index rows record the partition as "not recorded".
- The restore script has run end to end with a stub in place of `rerun_case.sh` only.
