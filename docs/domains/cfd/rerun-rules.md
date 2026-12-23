# CFD rerun rules: calm-water resistance with OpenFOAM

**Answer.** A resistance study runs as a fixed sequence of single runs on one machine, with one pinned OpenFOAM build, from one case template, through one script, `scripts/cfd/rerun_case.sh`. Each run keeps only what the analysis needs and deletes the rest at the end of the run:

- forces every iteration;
- residuals;
- wave probes;
- y+ on the hull;
- one free-surface and one hull snapshot at the final time;
- a manifest.

No case is moved between machines, restarted on a different build or kept "in case". That removes the job management, clean-up, back-up and copying that consumed the previous campaign.

The rules were proven on the DTCHull benchmark (Section 6). The calendar (Section 5) fits the benchmark phase into about two days of compute on the fastest host class, and the target-hull spot checks into about three more.

Companion pages: [study archive and restore test](study-archive.md), [open-source cases and speed-ups](open-source-and-speed-ups.md), [current practice](ship-resistance-cfd-practice.md), [road map](roadmaps/ship-resistance-cfd.md).

## 1. The rules

1. **One machine per study.**
   - Every run of a study, benchmark included, runs on the same host with the same rank count and decomposition. Scotch partitions are not repeatable even on one host ([decomposition record](decomposition-record.md), Table 2), so the first run's `cellDecomposition` is passed to later runs on the same mesh with `--partition`, and `decomposition-record.json` is kept with each run.
   - A run that is not finished is rerun from its start on that host, not continued elsewhere.
   - If the host must change, the study restarts with the benchmark.
2. **One OpenFOAM build, pinned.**
   - The study records `WM_PROJECT_VERSION` and the solver's `Build:` line.
   - `rerun_case.sh --pin <version>` refuses to run under any other version.
   - The benchmark and the target hull use the same build.
   - A release candidate or a locally compiled build is identified by its `Build:` string, not by its version number.
3. **One case template.**
   - Every run starts from a template directory with an `Allrun` (the DTCHull tutorial, or a hull case derived from it).
   - The template is copied, never edited in place; its MD5 list is stored with the results.
   - A study changes only declared parameters, such as the hull surface, speed, draft and trim. Any other change is a new template and restarts the benchmark.
4. **One run script, `rerun_case.sh`.** It:
   - pins the version;
   - sets the decomposition;
   - sets the write policy: only the final time is written, while function objects record every iteration;
   - adds residuals, y+ and the named probes and snapshots;
   - runs `Allrun`;
   - extracts the results;
   - deletes the scratch case.
5. **Scratch on local disk, results on the store.**
   - The case runs in a scratch directory on the host's local disk (`--work`, default `$TMPDIR/cfd-rerun`).
   - Only the results folder is written to the shared store.
6. **What is kept** (in `<out>/<run>/`):

   | File | Content | Typical size |
   |---|---|---|
   | `manifest.json` | host, CPU, cores, RAM, OpenFOAM version and build, ranks, decomposition, mesh cells, wall time per application, disk at peak and after clean-up | 2 kB |
   | `summary.json` | force mean, half-range and drift over the final window; y+ min, mean and max on the hull; final residuals | 5 kB |
   | `forces.csv.gz` | total, pressure and viscous force every iteration | under 1 MB |
   | `results.tar.zst` | all logs, `postProcessing/` (forces, residuals, wave probes, snapshots), `system/` and the transport and turbulence dictionaries | a few MB |
   | `final.tar.zst` (with `--keep-final`) | mesh and final fields, for a spot-check restart or a figure | about 0.1 to 0.2 kB per cell |
   | `template-md5.txt` | MD5 of every template file | 2 kB |
   | `cellDecomposition`, `decomposition-record.json` (decomposed runs) | the cell-to-rank map the run used; method, ranks, mesh and partition hashes, solver build | about 2 bytes per cell; 1 kB |

   Table 1. What a run keeps.

7. **What is deleted:** the whole scratch case, including:
   - `processor*` directories;
   - every intermediate time;
   - the reconstructed fields;
   - the feature-edge files;
   - `dynamicCode`.

   The mesh is not kept unless `--keep-final` is given, because the template rebuilds it in minutes.
8. **Time traces needed for a spot check are declared before the run,** as named function objects in a `--functions` file:
   - wave probes (`interfaceHeight`);
   - pressure probes;
   - a free-surface iso-surface and a hull-patch surface at the final time.

   Nothing is recovered from field dumps afterwards, because there are none.
9. **Convergence is judged from the force history only,** by the rule in the road map: a whole-cycle mean, U_I as the half-range of the final cycle, a rising envelope means not settled, and the budget is set in cycles. No value is quoted from a run that has not met it.
10. **One run at a time per host,** using the physical cores (not hyperthreads). A study's runs queue in a plain list processed in order. No scheduler, lane or chain tooling is needed for a study of ten runs.

## 2. Usage

```sh
scripts/cfd/rerun_case.sh \
  --case "$FOAM_TUTORIALS/multiphase/interFoam/RAS/DTCHull" \
  --out <results store>/<study> --np 16 --name dtchull-np16 \
  --functions docs/domains/cfd/benchmarks/dtchull/functions.txt \
  --pin v2606 --keep-final
```

- `FOAM_BASHRC` selects the installation; the default is `/usr/lib/openfoam/openfoam2606/etc/bashrc`.
- For a study of several runs, put one command per line in a text file and run it with `bash runs.txt` under `nohup`.
- The run takes its iteration count from the template's `endTime` or from `--end-time`.

## 3. Host classes and sizing

Measured throughput from earlier campaigns on about 6 M cells (interFoam LTS, one outer and two pressure correctors), and from the DTCHull benchmark (Section 6):

| Host class | Physical cores | RAM GB | Free disk | µs per cell-iteration | Role |
|---|---:|---:|---|---|---|
| A: 2-socket Xeon, Windows, native OpenFOAM build | 64 | 256 | about 0.7 TB on each of two data volumes | about 1.4 (60 ranks) | fastest by core count; build identity must be resolved before use |
| B: 20-core Arm workstation, Linux | 20 | 121 | about 1.3 TB | 1.0 to 1.6 (20 ranks) | fastest Linux host; recommended for a study |
| C: 2-socket Xeon E5 v3, Linux | 16 (32 threads) | 31 | about 0.1 TB local, store over 1 TB | 5.4 to 6.1 at 6 M cells (memory-bandwidth bound); 3.0 on DTCHull at 0.85 M cells (Section 6) | benchmarks up to about 3 M cells, meshing, post-processing |
| D: 8-core desktop with GPUs, Linux | 8 (6 for CFD) | 62 | about 60 GB | 2.9 to 3.5 | not for studies |

Table 2. Host classes. Free disk as recorded in the fleet machine register, 1 December 2026.

**Disk per run** (binary fields, double precision, interFoam with k-ω SST):

- One time directory holds about 10 fields. Cell fields plus the face flux come to roughly 100 bytes per cell.
- A decomposed copy doubles that, and the mesh adds about the same again.
- **For a 6 M-cell run,** one time directory is about 0.6 GB, and about 1.2 GB once it exists both decomposed and reconstructed.
- **What filled the disks before was not the time directories of one run.** It was what accumulated around the runs:
  - restart states kept so a chain could continue on another host;
  - mesh stores;
  - variants and pilots.

  In the previous campaign one host held 92 GB of case trees, of which about 3.2 GB was evidence, and 93 GB was copied between hosts to free it.
- **Under these rules:**
  - the peak is the mesh plus one final time, about 2 to 3 GB for 6 M cells;
  - about 0.5 GB is kept with `--keep-final`, or a few MB without it;
  - there is no restart state to carry, because runs are never continued elsewhere.
- Section 6 gives the measured figures for DTCHull.

**Run time** = cells × iterations × µs per cell-iteration:

- 6 M cells × 14 000 iterations at 1.4 µs is about 33 h.
- 3 M cells × 10 000 iterations is about 12 h.
- 1 M cells × 4 000 iterations is about 1.5 h on class A or B.

## 4. Speed-ups used, and their limits

1. **LTS steady free surface on a half domain:** the base case. A transient segment at Δt < 0.01 L/U is added only where the force history oscillates with a growing envelope, for example behind an immersed transom.
2. **One mesh per draft and trim, sized at the highest speed;** the 40-cells-per-wavelength rule is checked at the lowest speed.
3. **Warm start of the next speed or the finer grid** from the previous final fields (`mapFields`). This shortens the start-up transient, but the convergence rule is still applied in full.
4. **Gates before and after:**
   - Holtrop-Mennen and ITTC-57 × (1+k) bracket the expected total before a run.
   - After the run, hull friction is checked against the same solver's flat-plate friction.

   A result outside the bracket is investigated, not reported.
5. **Not used to produce numbers:** machine-learning surrogates, and potential-flow wave resistance on its own (see [speed-ups](open-source-and-speed-ups.md), Table 3).

## 5. Calendar

On one class B host (or class A once its build identity is resolved). Compute times follow Section 3:

| Day | Step | Runs | Compute | Gate to pass before the next step |
|---|---|---|---|---|
| 0 | DTCHull at the default mesh, on any host, to prove the script (done 2026-12-16; Section 6) | 1 | 2.9 h on class C | script runs end to end; disk drops as Table 1 |
| 1 | DTCHull at the default mesh on the study host, then the free-attitude variant (`DTCHullMoving`) | 2 | about 2 h + about 6 h | R_T within the published OpenFOAM band (-4 to -10 % fixed attitude); y+ within the wall-function range |
| 1 to 2 | DTCHull grid triplet at r = √2 (about 0.35, 1 and 2.8 M cells) | 3 | about 1 + 2 + 6 h | monotonic or oscillatory convergence; U_G stated |
| 2 to 3 | KCS Fn 0.26, double body (form factor) and free surface on the coarse and medium grids | 3 to 4 | about 1 day | (1+k) within 1.090 to 1.144; C_T within 3 % of 3.711 × 10⁻³ or the deficit explained |
| 4 to 6 | Target-hull spot checks: three conditions (shallow, middle and deep draft, zero trim, service speed) at about 3 M cells, one of them also on a fine grid | 4 | about 2.5 days | gates as above; compared with the earlier campaign values for the same conditions |

Table 3. Calendar for a rerun.

The benchmark phase (days 1 to 3) is the "couple of days". The spot checks show whether the corrected method moves the earlier numbers by more than their stated uncertainty; only then is a full matrix worth running.

## 6. Proof on the benchmark

The OpenFOAM v2606 `DTCHull` tutorial ran under `rerun_case.sh` on a class C host on 2026-12-16 (record: [benchmarks/dtchull](benchmarks/dtchull/README.md)).

| Item | Result |
|---|---|
| Mesh | 845 539 cells (tutorial default) |
| Wall time | 2.92 h end to end: meshing about 7 min, interFoam 4 000 LTS iterations in 2.81 h on 16 ranks (2.99 µs per cell-iteration) |
| R_T, whole model | 31.74 N against the tank value of 31.8 N (-0.2 %); U_I 2.4 % |
| Settled | window means after iteration 2 000 within ±0.8 %; envelope not growing |
| Disk, peak | 494 MB (the tutorial's own write policy: about 9 GB, estimate) |
| Disk, kept | 2.2 MB of results, plus 131 MB with `--keep-final` |
| Manual steps | none between launch and results |

Table 4. Benchmark proof of the rules.

The agreement with the tank value is not a validation. It is one grid with a rough-wall function, a fixed attitude and a friction and pressure split that differs from the tank's ([record](benchmarks/dtchull/README.md), Section 3). The study host repeats it on day 1 and adds the grid triplet.

On a class B host the same run is expected to take about 1 to 1.5 h, at 1.0 to 1.6 µs per cell-iteration (estimate).
