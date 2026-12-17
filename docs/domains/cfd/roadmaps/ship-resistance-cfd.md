# Ship calm-water resistance CFD with OpenFOAM

## Notepad

**Design question.** Can OpenFOAM in this repository give a calm-water resistance for a displacement hull, with a stated uncertainty, that agrees with tank data and stands up when compared with an empirical prediction (Holtrop-Mennen or a commercial tool)?

**Starting point.** The repository already holds most of the parts:

- a hull case builder for free-surface and double-body runs;
- force-settling tools;
- a three-grid GCI;
- ITTC-57 friction and Holtrop-Mennen;
- validation modules for KCS.

See [Implementations](#implementations).

**Gap.** The parts were never run as one validated chain before production use. A recent eleven-condition, three-speed campaign on a commercial hull did not produce consistent results.

- **Double-body form factors came out below 1.0 (k < 0).** Hull friction sat below the solver's own flat-plate friction: y+ 25 to 29 with `nutkWallFunction`, under three prism layers. Five of eleven steady solutions changed with the mesh partition.
- **Free-surface LTS runs at deep draft never settled.** The pressure force oscillated with growing amplitude in 12 of 33 cells.
- **No grid uncertainty was established on the hull.**
- **The KCS benchmark missed.** It ran before the matrix and was 8.5 % outside its own band, but the matrix proceeded.
- **Process.** Runs crossed six hosts, two OpenFOAM versions and four rank counts, and the convergence rule changed eleven times.

The research basis is [current practice](../ship-resistance-cfd-practice.md).

**Principle.** Validate first, then template, then the client hull. Each step has an acceptance criterion written down before its first run, and no step starts until the previous one meets its criterion.

## Implementations

| Part | Path | What it does | Tests |
|---|---|---|---|
| Free-surface hull case | [hull_case.py](../../../../src/digitalmodel/solvers/openfoam/hull_case.py) (`build_hull_case`), [templates/hull_resistance/](../../../../src/digitalmodel/solvers/openfoam/templates/hull_resistance/) | interFoam case from hull geometry: domain, refinement, layers, fields | `tests/solvers/openfoam/test_hull_case.py`, `test_hull_cell_scales.py`, `test_region_refinement.py` |
| Double-body hull case | [hull_double_body.py](../../../../src/digitalmodel/solvers/openfoam/hull_double_body.py) (`build_double_body_case`), [templates/hull_double_body/](../../../../src/digitalmodel/solvers/openfoam/templates/hull_double_body/) | simpleFoam case with a symmetry plane at the static waterline | `test_hull_double_body.py` |
| Near-wall checks | [wall_treatment.py](../../../../src/digitalmodel/solvers/openfoam/wall_treatment.py) (`assess_wall_treatment`), [near_wall_acceptance.py](../../../../src/digitalmodel/solvers/openfoam/near_wall_acceptance.py) | choose a wall function from y+ evidence; score near-wall resolution | `test_hull_wall_treatment.py`, `test_near_wall_acceptance.py` |
| Force settling | [force_cycle_average.py](../../../../src/digitalmodel/solvers/openfoam/force_cycle_average.py) (`envelope_trend`, `aitken`, `damped_fit`, `analyse`), [convergence_audit.py](../../../../src/digitalmodel/solvers/openfoam/convergence_audit.py) | cycle averages, envelope trend (rising means not settled), Aitken and damped-cosine estimates | `test_force_cycle_average.py`, `test_convergence_audit.py` |
| Grid uncertainty | [grid_convergence.py](../../../../src/digitalmodel/solvers/openfoam/grid_convergence.py) (`grid_convergence`, `gci_report`) | Roache / Celik three-grid GCI with observed order | `test_grid_convergence.py` |
| Campaign reduction | [resistance_campaign.py](../../../../src/digitalmodel/solvers/openfoam/resistance_campaign.py) (`evaluate_grids`, `analyze_campaign`), [matched_window_relative.py](../../../../src/digitalmodel/solvers/openfoam/matched_window_relative.py) | condition sweeps, three-grid studies, relative differences between runs | `test_resistance_campaign.py`, `test_matched_window_relative.py` |
| Form factor | [validation/double_body_form_factor.py](../../../../src/digitalmodel/solvers/openfoam/validation/double_body_form_factor.py) (`form_factor_verdict`, `evaluate_double_body_run`) | (1+k) from a double-body run, with sign and hull-class band checks | `tests/solvers/openfoam/validation/test_double_body_form_factor.py` |
| KCS resistance validation | [validation/ship_resistance.py](../../../../src/digitalmodel/solvers/openfoam/validation/ship_resistance.py), [validation/kcs_step1.py](../../../../src/digitalmodel/solvers/openfoam/validation/kcs_step1.py) (`three_grid_gci`) | KCS calm-water case, coefficient reduction, three-grid read-back | `test_ship_resistance.py`, `test_kcs_step1.py` |
| Empirical lines | [naval_architecture/holtrop_mennen.py](../../../../src/digitalmodel/naval_architecture/holtrop_mennen.py), [resistance.py](../../../../src/digitalmodel/naval_architecture/resistance.py) (`ittc_1957_cf`), [prohaska.py](../../../../src/digitalmodel/naval_architecture/prohaska.py) | Holtrop-Mennen total resistance, ITTC-57 friction, Prohaska form factor | `tests/naval_architecture/test_holtrop_mennen.py`, `test_friction_scaling.py` |
| Run cost | [data/run_cost_benchmarks.yml](../../../../src/digitalmodel/solvers/openfoam/data/run_cost_benchmarks.yml) | measured seconds per iteration by lane for double-body runs | `test_bench_metrics.py` |

Table 1. Existing OpenFOAM resistance parts. Operating notes are in [docs/domains/openfoam/](../../openfoam/), for example [force_convergence.md](../../openfoam/force_convergence.md) and [wall-treatment.md](../../openfoam/wall-treatment.md).

## Gaps

1. **No validated chain.**
   - KCS has a case and a read-back, but there is no recorded run of a three-grid KCS study against tank data on one version and one host class.
   - The double-body KCS form factor run in 2026-08 gave (1+k) 1.022 against the multi-code mean of 1.117, which is outside the ±2.5 % band set for it.
2. **Hull friction below flat-plate friction is not caught.**
   - `form_factor_verdict` rejects k < 0. No check compares the hull's friction coefficient with the same solver's flat-plate value at the same Re and y+.
   - That comparison is the direct symptom of an under-resolved boundary layer.
3. **Buffer-layer y+ is allowed through.**
   - A first-layer height designed for "y+ 30 with ITTC C_F" lands at y+ 25 to 29, because actual friction is lower than ITTC.
   - The near-wall gate should reject 5 < y+ < 30 for wall-function runs, and require y+ ≤ 1 for wall-resolved runs.
4. **No study manifest.** Version, build identity, host class, rank count and decomposition method are not pinned per study, and nothing rejects a run chain that changes any of them.
5. **Uncertainty methods are incomplete.**
   - `grid_convergence.py` implements the three-grid GCI only. Neither the Stern-Xing factor of safety nor the Eça-Hoekstra least-squares method (ITTC 7.5-03-01-01, 2024) is implemented.
   - There is no validation comparison of E against U_V.
6. **Four separate ITTC-57 implementations:**
   - `naval_architecture/resistance.py`;
   - `naval_architecture/friction_scaling.py`;
   - `validation/ship_resistance.py`;
   - `validation/double_body_form_factor.py` and `validation/referent_free_resistance.py`.
7. **No damping zone and no transient check for free-surface runs.**
   - The ESI v2312 templates carry no outlet damping.
   - LTS is used for the whole run, with no transient segment to confirm that the LTS end state is genuinely steady.
8. **Free sinkage and trim are not in the template.** Validation against free-model data needs two degrees of freedom.
9. **The provenance header of `run_cost_benchmarks.yml` is wrong.** It states `nutUSpaldingWallFunction`; the built cases in that campaign used `nutkWallFunction`.

## Next steps, in order

All runs follow the [rerun rules](../rerun-rules.md): one machine, one pinned build, one template, and one script (`scripts/cfd/rerun_case.sh`) that keeps forces, residuals, probes, y+ and a manifest and deletes the rest. Reusable open-source cases, proven speed-ups and libraries are in [open-source and speed-ups](../open-source-and-speed-ups.md).

### Step 0. DTCHull benchmark on the study host

- **Case.** The OpenFOAM `DTCHull` tutorial at its default mesh (LTS steady free surface, half domain, fixed attitude), then `DTCHullMoving` (free sinkage and trim). It ships with OpenFOAM and has tank data: C_T 3.670 × 10⁻³ at Fn 0.218, which is 15.9 N on the half model.
- **Grid triplet.** About 0.35, 1 and 2.8 M cells at r = √2.
- **Criterion.** Fixed-attitude R_T within the published OpenFOAM band of -4 to -10 % of the tank value; the free-attitude R_T closer to the tank value than the fixed-attitude R_T; U_G stated.
- **Why first.** It costs hours, not days, and it proves the host, build and script before KCS.

### Step 1. Validate on KCS before any client hull

- **Cases.**
  - **1a: double body.** KCS at model scale with rudder (λ 31.6, L_pp 7.2786 m, Re 1.26 × 10⁷, Fn 0.26), the condition of the 1.117 form-factor benchmark [practice ref. 9].
    - Re = V L_pp / ν = 2.196 m/s × 7.2786 m / 1.27 × 10⁻⁶ m²/s = 1.26 × 10⁷, with V and ν as stated for Tokyo 2015 Case 2.1 (fixture `tests/fixtures/test_vectors/marine/kcs_resistance_efd.yaml`, row `kcs_t2015_case_2_1_free_with_rudder`).
    - Re 1.4 × 10⁷ belongs to the other KCS campaign (Gothenburg 2000 and Tokyo 2005 Case 1.1: fixed even keel, bare hull, ν 1.1418 × 10⁻⁶ m²/s). The two campaigns are not blended.
  - **1b: free surface with free sinkage and trim.** KCS at Tokyo 2015 Case 2.1, Fr 0.26 and Fr 0.195. The lower Froude number tests short-wave resolution.
- **Grids.** Three grids at r = √2 in h, about 2.8 times the cells per step; a fourth grid if the first three are not monotonic (Eça-Hoekstra).
  - **Near-wall treatment, by case.** Both Step 1 cases are wall-resolved:
    - 1a: y+ ≤ 1 on the hull (average ≤ 0.5), for the form factor.
    - 1b at Fr 0.26: maximum hull y+ ≤ 2 on every grid. This cap is the pinned admission policy `config/cfd/kcs_step1_qa.json` (`kcs-step1-v1`, `mesh_limits.maximum_y_plus`), checked by `solvers/openfoam/validation/kcs_step1.py`.
    - Wall functions at y+ 30 to 100 are not admissible in Step 1 under `kcs-step1-v1`. They apply to Step 0 (the DTCHull tutorial's rough wall function) and are the generic range of the Step 2 near-wall gate.
    - A wall-function variant of 1b, and the Fr 0.195 case (the v1 policy pins Fr 0.26 only), require a reviewed policy revision (`kcs-step1-v2`, new digest) before they run. Until then Fr 0.195 is not run.
  - At least 40 cells per wavelength on the coarsest grid.
- **Run discipline.**
  - **One version and one build**, pinned by its `Build:` line; one host class; one rank count; one decomposition method.
  - **Free-surface runs:** an outlet damping zone, and LTS only to initialise, followed by a transient segment (Δt < 0.01 L/U, second-order time) long enough to average whole cycles.
- **Acceptance criteria, stated before running:**

  | Quantity | Reference | Criterion |
  |---|---|---|
  | 1a (1+k) | multi-code mean 1.117 ([practice](../ship-resistance-cfd-practice.md), ref. 9) | 1.090 to 1.144 (±2 standard deviations of the 1.2 % ensemble scatter) |
  | 1a hull C_F | the same solver's flat-plate C_F at the same Re and wall treatment | hull C_F ≥ plate C_F |
  | 1a and 1b grid uncertainty | ITTC 7.5-03-01-01 | U_G ≤ 2 % of C_T on the medium grid |
  | 1b C_T at Fr 0.26 | tank 3.711 × 10⁻³ | \|E\| < U_V, and \|E\| ≤ 3 % |
  | 1b sinkage and trim at Fr 0.26 | tank -1.394 × 10⁻² m and -0.169° | \|E\| ≤ 5 % sinkage, ≤ 10 % trim |
  | 1b C_T at Fr 0.195 | tank 3.475 × 10⁻³ | \|E\| ≤ 5 % (reported, not gating; runs only after the `kcs-step1-v2` policy revision) |
  | Iterative | final whole cycle | U_I ≤ 0.5 % of C_T and at least ten times smaller than U_G |

  Table 2. Step 1 acceptance criteria.

- **If Step 1 misses a criterion:** change one setting at a time on KCS, never on a client hull, and record each change and its effect.
- **Version decision.**
  - The ESI v2312 tooling here has no vertical damping fvModel. The OpenFOAM Foundation releases ship `verticalDamping` and the `DTCHullMoving` rigid-body set-up.
  - Choose one for free-surface work by a short damping smoke test on the KCS coarse grid. Use that version for both Step 1b and Step 3.

### Step 2. Make the standard case and its checks code, with tests

Each item fails closed and has a unit test with a passing and a failing fixture:

1. **Study manifest** (`solvers/openfoam/study_manifest.py`).
   - Records version, `Build:` line, host class, rank count, decomposition method, numerics profile and convergence rule.
   - Every run and every restart segment is checked against it; any change is rejected.
2. **Mesh gate.** Rejects the mesh on any of:
   - `checkMesh` failure;
   - maximum non-orthogonality above 70° without non-orthogonal correctors;
   - prism-layer coverage below 95 % of hull area;
   - a free-surface band coarser than 40 cells per wavelength at the lowest speed.
3. **Near-wall gate.** Area-weighted y+ distribution:
   - wall functions: at least 90 % of the wetted area at 30 to 100 (generic range; a case-specific policy such as `kcs-step1-v1` overrides it);
   - wall-resolved: at least 95 % at or below 1;
   - buffer-layer runs rejected.
4. **Friction plausibility.** Rejects a hull C_F below the same solver's flat-plate C_F, run once per wall treatment and Re.
5. **Convergence rule, fixed.**
   - The ITTC 7.5-03-01-01 §4.1 cycle rule already in `force_cycle_average.py`, extended so that the budget is in cycles, not iterations.
   - A rising envelope means not settled.
   - The transient is discarded before the first cycle, and the sign is checked.
6. **Uncertainty.**
   - Stern-Xing and Eça-Hoekstra beside the existing GCI.
   - `validation_comparison(E, U_D, U_I, U_G)` returning whether |E| < U_V.
   - A paired-difference uncertainty for comparing two conditions on one mesh family.
7. **One ITTC-57 function**, imported by the five modules in Gap 6.
8. **Report block.** One table per result giving the value, U_I, U_G, U_SN, the manifest hash and the acceptance verdict, so no number leaves without its uncertainty.

### Step 3. Only then, the client hull

- **Reduced matrix.** Start from the question the client asks, usually "how does resistance change with trim at each loading", and run the fewest conditions and speeds that answer it:
  - one speed (the service speed), trims at the extremes and at zero, per draft band;
  - plus the speed trend only at zero trim.
- **Grid uncertainty.** A grid triplet on one condition, preferably one with an empirical reference, carried to the others as U_G.
- **Trim differences.** Reported with the paired-difference uncertainty from the same mesh family. A difference smaller than that uncertainty is stated as not resolved, not as zero.
- **Cross-checks.**
  - Holtrop-Mennen on the same integrated geometry.
  - Any commercial empirical prediction the client supplies, on exactly the matching condition.
  - A difference larger than the combined uncertainty is a finding to explain before release, not a footnote.
- **Immersed transoms.** The double-body form factor is not used where the transom is immersed (ITTC 7.5-03-02-04); the free-surface total is used instead.

### Step 4. Compute

Measured rates from the 2026-08 and 2026-09 campaigns, on about 6 M cells with interFoam LTS (one outer, two pressure, one non-orthogonal corrector):

| Host class | Cores | Ranks | s per iteration | µs per cell-iteration |
|---|---:|---:|---:|---:|
| 2-socket Xeon, 64 cores | 64 | 60 | 8.4 typical (6.9 to 9.6) | about 1.4 |
| Arm workstation, 20 cores | 20 | 20 | 8.9 (7.3 to 10.4) | 1.0 to 1.6 |
| x86 desktop, 8 cores | 8 | 8 | 17 to 21 | 2.9 to 3.5 |
| 2-socket Xeon E5 v3, 16 cores | 16 | 8 to 14 | 33 to 37 (memory-bandwidth bound) | 5.4 to 6.1 |

Table 3. Measured interFoam throughput by host class. Double-body simpleFoam rates are in `run_cost_benchmarks.yml`.

- **Iterations needed.** Deep-draft LTS free-surface cells needed 10 000 to 16 000 iterations: a transient of about 5 000, then three cycles of up to 2 600 iterations.
- **Step 1 estimate.** Grids of about 1.1, 3 and 8.5 M cells, at 10 000 iterations each, on one 64-core or 20-core host:
  - about 4 h, 12 h and 33 h for the coarse, medium and fine grids per Froude number;
  - about 3 to 4 days of compute for 1b, and under 1 day for 1a.

  These are estimates from Table 3, not measurements.
- **Step 3 estimate.** A reduced matrix of about ten free-surface cells at 6 M cells and 14 000 iterations is about 33 h per cell, so about 14 days on one host. Two identical hosts halve this; two different host classes in one study are not allowed.
- **Host classes.** The 16-core E5 v3 hosts run about four times slower per iteration than the two fastest classes. They should take meshing, post-processing and double-body runs only.
