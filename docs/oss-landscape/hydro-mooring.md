# Open-source landscape: hydrodynamics, mooring and floating systems

**Answer (batch c135, 2026-12-22).** Three open-source additions are recommended; none replaces an existing calculation:

1. **ADD MoorDyn** (BSD-3-Clause) as an optional dynamic mooring-line adapter. The pilot reproduces the repository catenary solver to within 0.083 % in horizontal tension on two existing worked examples at 40 segments. A prescribed 5 m, 10 s fairlead surge gives a peak tension 1.92 times the quasi-static value. The current quasi-static chain cannot produce that figure.
   Adapter since #5778: `src/digitalmodel/subsea/mooring_analysis/moordyn_adapter.py` (fairlead tension history in kN, static-residual and 20/40/80 segment-convergence guards, coefficients required with their basis); test `tests/subsea/mooring_analysis/test_moordyn_adapter.py`. Optional extra `mooring-dynamics` (`moordyn==2.7.2`). Matched cases against hand calculations and the published Low and Langley (OMAE 2006) fairlead-oscillation curves: [moordyn-matched-cases.md](moordyn-matched-cases.md).
2. **ADD pyHAMS/HAMS** (Apache-2.0) as a second, independent open boundary element method (BEM) solver. It cross-checks the existing Capytaine wrapper without an AQWA or OrcaWave licence. On the case 2.1 cylinder it is within 0.87 % of the held OrcaWave reference, against 2.45 % for Capytaine, but takes 10.5 s against 2.1 s.
3. **ADD OpenFAST** (Apache-2.0) as an external program called by subprocess. It is the coupled floating-wind chain (HydroDyn + MoorDyn + ElastoDyn) behind the existing RAFT and quasi-static screening.

Capytaine, MoorPy, RAFT (openraft) and wavespectra are already wrapped here, and the review keeps them. Section 4 times every package on shared worked examples and assigns each job to the fastest tool that agrees with the comparator. NEMOH v3, BEMRosetta and meshmagick are GPL-3.0. They are SKIP as dependencies and can be used only as external programs. WEC-Sim requires MATLAB/Simulink and is SKIP.

## 1. What this repository already does

- **Diffraction and RAO workflows.** `hydrodynamics/diffraction/` builds AQWA and OrcaWave decks from a `DiffractionSpec`, runs them, parses `.LIS`/`.AH1` results and holds the benchmark and verdict tooling. Both solvers need licences. `orcawave/` post-processes RAOs, drift and motion statistics.
- **Open BEM already wrapped.** `hydrodynamics/capytaine/` (Capytaine 3.1.0, pinned in the `fowt` extra) solves radiation and diffraction and computes RAOs, a lid for irregular frequencies and mean drift. A cylinder benchmark is included. `hydrodynamics/bemrosetta/` parses and converts AQWA output and panel meshes in Python. It does not call the GPL BEMRosetta program.
- **Wave spectra.** `hydrodynamics/wave_spectra.py` (JONSWAP and others) and an optional `hydrodynamics/wavespectra_adapter.py` (wavespectra 4.9.0, `test` extra).
- **Catenary and mooring statics.** There are three catenary solvers. `marine_ops/marine_analysis/catenary/solver.py` is elastic, with a frictionless seabed (Jonkman 2007 equations). `subsea/mooring_analysis/catenary.py` covers grounded inextensible lines and stiffness. `orcaflex/mooring_design.py` is the third. An optional `subsea/mooring_analysis/moorpy_adapter.py` uses MoorPy 1.3.0. Test vectors live in `tests/fixtures/test_vectors/mooring_risers/`.
- **Mooring fatigue.** `mooring_fatigue/` screens chain and wire with component T-N curves. `synthetic_rope_mooring_fatigue/` covers synthetic rope, and `fatigue`/`rao_spectral_fatigue` cover spectral damage. All of these take tension ranges as input. No module produces dynamic line tension without OrcaFlex.
- **Floating wind chain.** `floating_wind/` holds the solver chain, the IEA-15 and OC4 OrcaFlex specs, a flexible-body specification and the static checks. `marine_ops/fowt_quasi_static/` couples Capytaine and MoorPy quasi-statically. `marine_ops/fowt_raft/` is an optional RAFT (openraft 2.0.4) adapter for natural periods and load cases.
- **Tests.** There are about 395 test files under `tests/hydrodynamics`, 35 under `tests/subsea/mooring_analysis`, 22 under `tests/floating_wind`, 9 for the catenary reference solvers and 7 for the FOWT quasi-static chain.

**Gap.** No open solver here produces time-domain line dynamics, an independent second BEM result or a coupled aero-hydro-servo-elastic floating wind response. Each of those needs OrcaFlex, AQWA or OrcaWave today.

## 2. Candidates and scores

Scores run from 1 (poor) to 5 (good). Licence: 5 means permissive and usable as a dependency, 3 means GPL and usable only by subprocess, 1 means unusable. Effort: 5 means least effort.

| Candidate | URL | Licence (SPDX) | Last release (PyPI or project) | Language / API | Validation evidence | Plug-in route | Replaces / adds | Fit | Maturity | Licence | Validation | Effort | Recommendation |
|---|---|---|---|---|---|---|---|---|---|---|---|---|---|
| MoorDyn | https://github.com/FloatingArrayDesign/MoorDyn | BSD-3-Clause | 2.7.2, 2026-10-06; manylinux wheels | C++ core, Python `moordyn` (Create/Init/Step) | Hall & Goupee 2015 basin comparison; NREL/CP-5000-76555 (v2); the OC-series studies use it inside OpenFAST; pilot below | Optional adapter, `pip install moordyn` | Adds dynamic tension for mooring fatigue and extremes | 5 | 4 | 5 | 4 | 4 | **ADD** |
| pyHAMS / HAMS | https://github.com/WISDEM/pyHAMS | Apache-2.0 | 1.3.1, 2025-09-20; wheels with bundled gfortran | Fortran core, thin Python wrapper writing WAMIT-format files | Liu 2019 (JMSE 7(3):81) against analytical solutions; Raghavan et al. 2024 against WAMIT | Optional adapter, `pip install pyhams` (installed cleanly here) | Adds an independent second BEM to cross-check Capytaine | 4 | 3 | 5 | 4 | 3 | **ADD** |
| OpenFAST | https://github.com/OpenFAST/openfast | Apache-2.0 | Release cadence on GitHub; activity not established in this run | Fortran/C executables; Python toolbox `openfast_toolbox` | OC3–OC7 code comparisons and basin validation (OC6 Phase IV is cited in `docs/research/hydrodynamics-industry-practice.md`) | External program by subprocess, plus file writers and readers | Adds coupled BEM + mooring + elastic floating wind | 4 | 5 | 5 | 5 | 2 | **ADD** |
| Capytaine | https://github.com/capytaine/capytaine | Apache-2.0 (LICENSE file in the 3.1.0 wheel) | 3.1.0, 2026-11-30 | Python + Fortran | Comparisons with WAMIT and Nemoh; repository cylinder benchmark | Already an optional `fowt` extra | Already wrapped | 5 | 5 | 5 | 4 | 5 | Keep (in use) |
| MoorPy | https://github.com/NREL/MoorPy | BSD-3-Clause | 1.3.0, 2026-03-30 | Python | Catenary equations match the repository fixture; used by RAFT | Already an optional adapter | Already wrapped | 5 | 4 | 5 | 4 | 5 | Keep (in use) |
| RAFT (openraft) | https://github.com/WISDEM/RAFT | Apache-2.0 | 2.0.4, 2026-04-16 | Python | Comparisons with OpenFAST in the RAFT papers | Already an optional adapter | Already wrapped | 4 | 3 | 5 | 3 | 5 | Keep (in use) |
| wavespectra | https://github.com/wavespectra/wavespectra | MIT | 4.10.1, 2026-12-02 (repository tests 4.9.0) | Python, xarray | Spectral-parameter unit tests | Already an optional adapter | Already wrapped | 3 | 4 | 5 | 3 | 5 | WATCH (bump to 4.10 separately) |
| MHKiT-Python | https://github.com/MHKiT-Software/MHKiT-Python | BSD-3-Clause | 1.1.2, 2026-08-07 | Python | Sandia/NREL example notebooks | Optional adapter | Could add wave-resource and extreme-value cross-checks | 2 | 4 | 5 | 3 | 4 | WATCH |
| welib | https://github.com/ebranlard/welib | MIT | 4.2.1, 2026-08-19 | Python | Author's research use | Optional adapter | OpenFAST file I/O and linear FOWT models | 2 | 2 | 5 | 2 | 4 | WATCH |
| NEMOH v3 | https://gitlab.com/lheea/Nemoh | GPL-3.0 | v3.0.0, 2022-12 (GitHub mirror archived 2024-10) | Fortran executables | Kurnia et al. 2023 (CPC) | Subprocess only | Duplicates Capytaine | 2 | 3 | 3 | 4 | 2 | SKIP |
| BEMRosetta (program) | https://github.com/BEMRosetta/BEMRosetta | GPL-3.0 | not established | C++ GUI and CLI | Format round-trips | Subprocess only | Duplicates the in-repo Python converters | 2 | 3 | 3 | 2 | 3 | SKIP |
| meshmagick | https://github.com/LHEEA/meshmagick | GPL-3.0 | 1.0.5 docs | Python | none published | Subprocess only, never imported | Duplicates Capytaine and gmsh meshing | 1 | 2 | 3 | 1 | 3 | SKIP |
| WEC-Sim | https://github.com/WEC-Sim/WEC-Sim | Apache-2.0 | not established | MATLAB/Simulink | WEC-Sim validation cases | Needs a MATLAB licence | Out of scope for a licence-free route | 1 | 4 | 2 | 4 | 1 | SKIP |

Table 1. Scored candidates. Release dates come from PyPI JSON metadata retrieved on 2026-12-22, and licences from PyPI classifiers, the wheel `LICENSE` files and the project pages. Stars and commits in the last six months are **not established** for every candidate. This session's GitHub access is limited to this repository, so the GitHub API refused third-party repositories. Rerun the activity check from an unrestricted session before acting on maturity scores.

## 3. Pilot: MoorDyn against the repository catenary solver

Script: `scripts/oss_pilots/moordyn_catenary_pilot.py`. Test: `tests/scripts/test_oss_pilot_moordyn.py`, which skips cleanly when `moordyn` is absent. MoorDyn 2.7.2 ran on Python 3.12 and Linux x86-64. Seawater density was 1025 kg/m³ and g 9.81 m/s². MoorDyn takes mass per length and diameter, and the pilot matches the submerged weight to each worked example. Static values are the mean fairlead force over the second half of a 2 s fixed-fairlead hold that follows MoorDyn's dynamic-relaxation initial condition.

| Case (worked example) | Quantity | Repository `CatenarySolver` | MoorDyn 20 seg | MoorDyn 40 seg | MoorDyn 80 seg | Run time, repository / MoorDyn 40 seg |
|---|---|---|---|---|---|---|
| Suspended elastic line: L 1000 m, X 800 m, Y 100 m, w 1962 N/m, EA 6.4e10 N (fixture `mooring_catenary_solver.yaml`) | H, N | 671 447.4 | 658 762.7 (−1.889 %) | 671 293.8 (−0.023 %) | 671 417.5 (−0.004 %) | 0.35 ms / 5.98 s |
| | T fairlead, N | 1 288 794.0 | 1 265 581.0 (−1.801 %) | 1 288 698.3 (−0.007 %) | 1 288 775.0 (−0.001 %) | |
| Grounded line: a = z = 100 m, w 100 N/m, 200 m on a frictionless bed, EA 1e9 N (`test_solver_seabed_contact.py`; closed form H 10 000 N, T 20 000 N for EA → ∞) | H, N | 9 997.2 | 9 983.8 (−0.134 %) | 10 005.5 (+0.083 %) | 9 994.8 (−0.023 %) | 0.67 ms / 11.24 s |
| | T fairlead, N | 19 997.0 | 19 984.6 (−0.062 %) | 20 007.3 (+0.051 %) | 19 994.4 (−0.013 %) | |
| Grounded line with prescribed fairlead surge, 5 m amplitude and 10 s period | Peak T, N | 23 744.9 quasi-static at +5 m | 46 809.5 (×1.971) | 45 555.0 (×1.919) | 45 692.5 (×1.924) | 7.5 ms / 140.4 s |

Table 2. Pilot results. Percentages are MoorDyn relative to the repository solver. The ratio in the surge row is MoorDyn's peak dynamic tension over the third cycle divided by the quasi-static tension at maximum offset. The revised surge run uses the starting position and mean velocity of each 0.05 s interval. Its wall times include concurrent test workloads.

**Findings.**

- The static results agree to within 0.083 % at 40 and 80 segments in both cases. The difference falls as segments are added, which is consistent with lumped-mass discretisation error. Static agreement confirms the input mapping (weight, EA, seabed). It does not validate MoorDyn's dynamics.
- At 20 segments the stiff suspended line (EA 6.4e10 N) had not settled. The initial-condition stage ended in 0.06 s, and the result is 1.9 % low. Right after `Init`, the first `Step` returned about 0.2 % of the converged tension with no error code. The adapter therefore holds the line and averages the force. A production adapter shall check the static residual and segment convergence, and shall not trust the return code alone.
- The dynamic amplification of 1.92 depends on the assumed drag coefficients (normal Cd 1.2, tangential 0.2, normal Ca 1.0) and on the light 100 N/m line. It is a capability demonstration, not a design value. Dynamic amplification for a project line is **not established**; that needs project line properties, sourced hydrodynamic coefficients and fairlead motions from the vessel RAOs.
- The corrected surge peak at 40 segments is 5.4% below the earlier result. Increasing the resolution to 80 segments changes the peak by 0.3%.

### 3a. Pilot: pyHAMS against the analytical heave solution (#5779)

Script: `scripts/oss_pilots/pyhams_cylinder_pilot.py`; test: `tests/scripts/test_oss_pilot_pyhams.py` (the solver test skips without pyhams). Case 2.1 cylinder (radius 1 m, draft 0.5 m, 1000 kg/m3) in 10 m of water, 384 panels, pyHAMS 1.3.1. Comparator: `hydrodynamics/diffraction/analytical_cylinder.py` (eigenfunction heave solution).

| omega, rad/s | A33 HAMS, kg | A33 analytical, kg | Difference | B33 HAMS, N s/m | B33 analytical, N s/m | Difference |
|---:|---:|---:|---:|---:|---:|---:|
| 0.50 | 2436.3 | 2412.0 | +1.01 % | 135.4 | 137.4 | -1.52 % |
| 1.00 | 2376.6 | 2352.5 | +1.03 % | 377.0 | 383.6 | -1.71 % |
| 1.50 | 2254.7 | 2228.9 | +1.16 % | 857.3 | 875.3 | -2.06 % |
| 2.00 | 1991.5 | 1959.4 | +1.64 % | 1330.3 | 1366.3 | -2.64 % |
| 3.00 | 1605.7 | 1557.0 | +3.13 % | 1385.0 | 1454.8 | -4.79 % |

Table 2a. pyHAMS heave coefficients against the analytical solution, run on 22 December 2026 (46 s on 4 threads; the same mesh in infinite depth takes about 1 s).

- `pyhams.write_control_file` writes the depth as `-waterDepth`, and HAMS reads a negative depth as infinite depth: 10 m and 100 m gave identical output. The pilot passes `-depth` so that HAMS gets the finite depth. Callers of pyHAMS should check this.
- The difference grows with frequency at this mesh (four wall rows over 0.5 m draft). Mesh convergence of the finite-depth run is not established: the 1536-panel run did not finish in 10 minutes.
- The Capytaine comparison and excitation forces are in section 3b.

### 3b. Pilot: pyHAMS against Capytaine on the same mesh (#5779)

`--capytaine` runs Capytaine 3.1.0 on the same 384 panels, depth, density and g = 9.81 m/s2. Excitation is the diffraction plus Froude-Krylov force at heading 0, per metre of wave amplitude. Capytaine 3.1.0 needed numpy 2 when installed, and the core dependencies pin numpy < 2, so it runs in its own environment (see the script docstring). Each cell holds the pyHAMS value and its difference from Capytaine.

| omega, rad/s | A33, kg | B33, N s/m | A11, kg | B11, N s/m | X3, N/m | X1, N/m |
|---:|---:|---:|---:|---:|---:|---:|
| 0.50 | 2436.3 (+3.65 %) | 135.4 (+3.71 %) | 674.6 (-3.05 %) | 0.1 (-5.98 %) | 29585.6 (-0.25 %) | 1155.3 (-0.23 %) |
| 1.00 | 2376.7 (+3.68 %) | 377.0 (+3.50 %) | 700.8 (-3.08 %) | 1.8 (-5.92 %) | 26730.2 (-0.46 %) | 2628.8 (-0.25 %) |
| 1.50 | 2254.7 (+3.69 %) | 857.3 (+3.23 %) | 758.0 (-3.12 %) | 20.7 (-5.82 %) | 22386.6 (-0.78 %) | 4944.4 (-0.31 %) |
| 2.00 | 1991.5 (+3.89 %) | 1330.2 (+3.06 %) | 853.8 (-3.15 %) | 145.0 (-5.75 %) | 17730.6 (-1.12 %) | 8311.8 (-0.41 %) |
| 3.00 | 1605.7 (+4.38 %) | 1385.1 (+3.07 %) | 906.5 (-2.23 %) | 1472.5 (-4.77 %) | 9836.3 (-1.88 %) | 14386.5 (-0.15 %) |

Table 2b. pyHAMS 1.3.1 against Capytaine 3.1.0, case 2.1 cylinder, 10 m depth, 384 panels, run on 22 December 2026 on aarch64 (pyHAMS 8.8 s, Capytaine 3.8 s).

- Excitation agrees within 1.9 %; added mass and damping differ by 2.2 % to 6.0 %.
- Most of the radiation gap comes from Capytaine's default indirect formulation. At 0.5, 1 and 2 rad/s, Capytaine with `method="direct"` agrees with pyHAMS within 0.9 % in A33, B33 and surge A11 on these panels and is +0.5 % to +0.9 % from the analytical A33; both direct solvers remain 1.45 % to 2.64 % below the analytical B33 (`pyhams-matched-cases.md`, Table 3, 23 December 2026).
- For heave added mass the analytical solution lies between the two codes: at 0.5 rad/s Capytaine gives A33 2350.5 kg (-2.55 %) against +1.01 % for pyHAMS (Table 2a), and the same holds at all five frequencies. Heave damping is not bracketed: both codes are below the analytical value at every frequency. At 0.5 rad/s Capytaine gives B33 130.5 N s/m (-5.0 %) and pyHAMS -1.52 %. Across the five frequencies Capytaine B33 is -5.0 % to -7.6 % against the Table 2a analytical reference (module default g = 9.80665 m/s2), from `(1 + Table 2a %) / (1 + Table 2b %) - 1`: 100 × (0.9848 / 1.0371 − 1) = −5.04 % at 0.5 rad/s and 100 × (0.9521 / 1.0307 − 1) = −7.63 % at 3 rad/s. Half a last digit on both printed percentages keeps every row within one decimal (−5.02 % to −7.64 %); the unrounded runs were not kept, so two decimals are not claimed.
- Both codes use one mesh, so this is a representation check, not an independent validation (`.claude/rules/geometry-validation.md`). Surge coefficients and excitation have no analytical comparator here; mesh convergence is not established.

## 4. Timing and tool choice

Script: `scripts/oss_pilots/time_packages.py`. Test: `tests/scripts/test_oss_time_packages.py`. Each job runs on an existing worked example with the same inputs for every package. A time is reported only next to the agreement on that example. Times are wall-clock medians of 3 runs on a 4-CPU Linux sandbox with Python 3.12. Cold import times come from a fresh interpreter. Absolute values vary by machine. The ratios are the useful result.

| Job (worked example) | Tool | Result | Agreement with comparator | Median time |
|---|---|---|---|---|
| Static catenary, suspended (fixture, H 671 447.442 N) | repository `CatenarySolver` | H 671 447.4 N | fixture to 5e-7 N | 1.30 ms |
| | MoorPy 1.3.0 `catenary` | H 671 447.4 N | repository to 7e-10 relative | 0.19 ms |
| | MoorDyn 2.7.2, 40 segments | H 671 293.8 N | −0.023 % | 6.3 s |
| Static catenary, grounded (closed form H 10 kN for EA → ∞) | repository `CatenarySolver` | H 9 997.2 N | — | 2.19 ms |
| | MoorPy 1.3.0 `catenary` | H 9 997.2 N | repository to 1e-8 relative | 0.39 ms |
| | MoorDyn 2.7.2, 40 segments | H 10 005.5 N | +0.083 % | 9.5 s |
| Line dynamics, grounded line, 5 m and 10 s surge | MoorDyn 2.7.2, 40 segments | peak T 45 555.0 N (1.92 × quasi-static) | no open comparator | not remeasured as a median |
| BEM, case 2.1 cylinder, 1024 panels, 10 frequencies (held OrcaWave reference) | Capytaine 3.1.0 | A33 at 0.5 rad/s 2 419.8 kg (reference 2 475.1 kg) | max error 2.42 % (A11), 2.23 % (A33), 2.45 % (B33) of peak | 2.1 s (first run in a fresh environment 20 s) |
| | pyHAMS 1.3.1, 1 thread | A33 at 0.5 rad/s 2 478.2 kg | max error 0.11 % (A11), 0.19 % (A33), 0.87 % (B33) of peak | 11.3 s |
| | pyHAMS 1.3.1, 4 threads | same | same | 10.5 s |
| JONSWAP, Hs 3 m, Tp 10 s, γ 3.3, 200 points 0.1–3.0 rad/s | repository `WaveSpectra.jonswap` | Hm0 3.000 m | Hs renormalised by design | 0.88 ms |
| | wavespectra 4.10.1 `jonswap` | Hm0 2.998 m | −0.08 % (no band renormalisation) | 3.2 ms |

Table 3. Package timing on shared worked examples. Errors for the cylinder are the maximum absolute difference from the held OrcaWave entry over the 10 frequencies, as a percentage of the peak reference value. Both BEM codes use the same mesh, so their agreement is a representation check and not an independent validation (`.claude/rules/geometry-validation.md`).

| Package | Cold import |
|---|---|
| numpy | 0.04 s |
| scipy | 0.06 s |
| moorpy | 0.41 s |
| moordyn | 0.01 s |
| capytaine | 0.64 s |
| pyhams | < 0.001 s |
| wavespectra | 0.59 s |

Table 4. Cold import time of each package in a fresh interpreter (median of 3).

**Right tool for each job.**

| Job | Use | Do not use | Reason (Tables 3 and 4) |
|---|---|---|---|
| Single-line static catenary in a report | repository `CatenarySolver` | MoorDyn | Sourced equations and test vectors already exist. 1–2 ms is not a bottleneck. MoorDyn is 4 300–4 900 times slower for the same static answer. |
| Static sweeps, mooring-system equilibrium and offset–tension curves | MoorPy (existing adapter) | MoorDyn, the repository solver in a Python loop | MoorPy agrees with the repository to 1e-8 and is 5.6–6.8 times faster per line. It also solves multi-line systems. |
| Dynamic line tension for fatigue and extremes | MoorDyn (#5778) | quasi-static tools | Only MoorDyn includes line inertia and drag. Peak tension was 1.92 times quasi-static in the pilot. |
| Routine diffraction and RAOs | Capytaine (existing wrapper) | pyHAMS | 5 times faster than pyHAMS on the cylinder, and it adds lid, mean drift and mesh tools. |
| Independent BEM cross-check before issuing coefficients | pyHAMS (#5779) | a second Capytaine run | A second Green-function code. On this case it is closer to the OrcaWave reference (0.87 % against 2.45 %). |
| Parametric spectra (JONSWAP, PM) | repository `WaveSpectra` | wavespectra | 3.6 times faster with no 0.6 s import, and Hs is renormalised to the input. |
| Measured, directional or file-based spectra (netCDF, SWAN, WW3) | wavespectra (existing adapter) | the repository spectra | Readers and directional statistics that the repository does not implement. |
| Coupled aero-hydro-servo-elastic floating wind | OpenFAST by subprocess (#5780) | RAFT or the quasi-static chain for final loads | RAFT stays the fast frequency-domain screen. Coupled time-domain loads need OpenFAST. |

Table 5. Tool assignment by job.

**Speed rules for the ecosystem.**

- Keep optional packages imported inside the function that uses them, as the existing adapters do. MoorPy, Capytaine and wavespectra cost 0.4–0.6 s each at import, which every CLI start and test collection would otherwise pay.
- Pass `numThreads` to pyHAMS only after checking its effect. Four threads saved 7 % here (11.3 s to 10.5 s), so CI and sweeps should parallelise over cases rather than threads.
- Capytaine's first run in a fresh environment took 20 s and later runs 2.1 s. Warm the cache once per CI job, not per test.
- MoorDyn's cost scales with segments and the stiff-line time step (6–19 s for 40–80 segments here). Use it only for dynamic jobs, and mark its tests `slow` beyond one short case.
- Check results, not return codes. pyHAMS with depth 0 returned NaN. With a negative depth argument it solved a finite-depth case (A33 1.8 times the reference) without an error. MoorDyn returned unsettled tensions at 20 segments.

## 5. Recommendation and risks

| Rank | Candidate | Action | First step | Main risks |
|---|---|---|---|---|
| 1 | MoorDyn (#5778) | ADD as an optional adapter under `subsea/mooring_analysis/` | Promote the pilot to an adapter that takes `MooringLineProperties` and a fairlead motion history, returns a tension history, and feeds `mooring_fatigue` rainflow. Add a segment-convergence and static-residual guard. | Unconverged initial conditions return silently (seen at 20 segments). Results are sensitive to the time step for stiff lines. Hydrodynamic coefficients need a source. The Python API has changed between minor versions, so pin `moordyn==2.7.2`. |
| 2 | pyHAMS / HAMS (#5779) | ADD as an optional adapter beside `hydrodynamics/capytaine/` | Promote the timing job in `scripts/oss_pilots/time_packages.py` (case 2.1 cylinder, within 0.87 % of the held OrcaWave entry) to an adapter, and add excitation forces and a finite-depth case. Two codes sharing one mesh is still a representation check, not a cross-solver validation (`.claude/rules/geometry-validation.md`). | The release cadence is slow (latest 2025-09). The wrapper writes and reads files. The depth argument is negated silently (see section 4). Four threads gave only a 7 % speed-up. No QTF. Fortran runtime libraries are bundled in the wheel. |
| 3 | OpenFAST (#5780) | ADD as an external program by subprocess | Write HydroDyn WAMIT-format files from Capytaine output (`.1`, `.3`, `.hst`) and run the OC4 semisubmersible case already specified in `floating_wind/oc4_orcaflex_spec.py`. Compare natural periods with RAFT and OrcaFlex. | Large effort. The executable comes from conda-forge or a source build. Input decks change between versions. CI cost is high, so the run belongs in nightly jobs only. |

Table 6. Recommended additions, ranked.

General risks: every candidate stays optional and none becomes a required dependency. GPL-3.0 programs (NEMOH v3, BEMRosetta, meshmagick) may be run only as external programs and shall never be vendored or imported. Open-source results do not replace licensed-solver deliverables until each workflow passes its own benchmark against a sourced comparator.

## Sources

- PyPI JSON metadata for capytaine, pyhams, moorpy, moordyn, openraft, wavespectra, mhkit, welib and floris, retrieved 2026-12-22.
- MoorDyn v2: M. Hall, NREL/CP-5000-76555 (2020), https://www.nrel.gov/docs/fy20osti/76555.pdf.
- HAMS: Y. Liu, *J. Mar. Sci. Eng.* 7(3):81 (2019), https://www.mdpi.com/2077-1312/7/3/81. HAMS-MREL against WAMIT: Raghavan et al. (2024), https://tethys-engineering.pnnl.gov/sites/default/files/publications/Raghavan_et_al_2024.pdf.
- NEMOH v3 release and licence: https://lheea.ec-nantes.fr/lheea/news-and-events/release-of-nemoh-v3-0-0 and https://gitlab.com/lheea/Nemoh/-/blob/master/LICENSE.txt.
- meshmagick licence: https://lheea.github.io/meshmagick. BEMRosetta: https://github.com/BEMRosetta/BEMRosetta.
- Catenary equations: J. Jonkman, NREL/TP-500-41958 (2007), https://docs.nlr.gov/docs/fy08osti/41958.pdf.

## Update, 29 December 2026 (Tuesday scout)

### Answer

1. **ADD virocon 2.4.0** (MIT) as an optional joint-model fit and contour adapter ([#9445](https://github.com/vamseeachanta/digitalmodel/issues/9445)). Its IFORM contour agrees with `hydrodynamics.extreme_value.iform_contour_hs_tp` to 5.8e-13 relative in Hs on the same model. It adds two things the repository lacks: a Hs–Tp joint-model fit, and ISORM and highest-density contours. virocon is already in `uv.lock` and the `test` extra through `metocean-stats==1.2.0`, so no new install is needed.
2. **WATCH openfast-io 5.0.1** (Apache-2.0, PyPI upload 28 Dec 2026). It reads and writes OpenFAST input decks in Python. The #5780 chain already writes its own decay deck, so openfast-io is a possible round-trip check of that deck, not a replacement.
3. **WATCH pyextremes 2.7.1** (MIT, 28 Dec 2026) and **wisdem 4.3.0** (Apache-2.0, 29 Nov 2026). pyextremes is the peaks-over-threshold engine inside metocean-stats; a direct use for MoorDyn tension maxima waits for a dynamic tension record long enough to decluster.
4. No release since 22 Dec for moordyn 2.7.2, pyhams 1.3.1, capytaine 3.1.0, moorpy 1.3.0, openraft 2.0.4, wavespectra 4.10.1, mhkit 1.1.2 or welib 4.2.1.

### 1. Candidates

| Candidate | Licence (SPDX) | Latest (PyPI upload) | Fit | Plug-in route | Verdict |
|---|---|---|---|---|---|
| virocon | MIT | 2.4.0, 2025-04-09 | Hs–Tp joint fit; IFORM, ISORM, direct-sampling and highest-density contours | Optional adapter beside `hydrodynamics/extreme_value.py`; already locked | **ADD** (#9445) |
| openfast-io | Apache-2.0 | 5.0.1, 2026-12-28 | OpenFAST deck reader and writer | Optional round-trip check under #5780 | WATCH |
| pyextremes | MIT | 2.7.1, 2026-12-28 | POT and block-maxima EVA with bootstrap intervals | Already reached through metocean-stats adapters | WATCH |
| wisdem | Apache-2.0 | 4.3.0, 2026-11-29 | Turbine and floating-platform sizing (FloatingSE) | Large framework; no worked example here | WATCH |
| floris | BSD-3-Clause | 4.7, 2026-10-13 | Wind-farm wake steady state | Outside hydro and mooring scope | SKIP |
| pyMAP (MAP++) | MIT | 0.36.7, 2024-04-27 | Quasi-static multi-segment mooring | Duplicates MoorPy (Table 5) | SKIP |
| mapsys | proprietary classifier | 0.0.1, 2025-10-05 | MAP++ packaging | Licence classifier conflicts with its BSD text; not established | SKIP |
| wecopttool | GPL-3.0 | 3.3.0, 2026-10-15 | Wave-energy control co-design | GPL; out of scope | SKIP |

Table 7. Candidates screened on 29 Dec 2026. Versions, dates and licences come from the PyPI JSON API. GitHub activity is not established; this session's GitHub API reaches only this repository.

### 2. Pilot: virocon contours against the repository IFORM contour

Script: `scripts/oss_pilots/virocon_contour_crosscheck.py`. Test: `tests/scripts/test_oss_pilot_virocon.py`, which skips when virocon is absent; the highest-density case is marked `slow`. virocon 2.4.0 ran on Python 3.12, NumPy and SciPy from the project `test` extra. The model is the synthetic one of `tests/unit/hydrodynamics/test_extreme_value.py`: Weibull Hs with shape 1.4, scale 2.0 m and location 0.5 m; lognormal Tp with mu(h) = 0.5 + 1.2 h^0.25 and sigma(h) = 0.06 + 0.25 exp(−0.3 h). The coefficients are illustrative and represent no site. Return period 100 years, 3-hour sea states, alpha 3.4223e-6, beta 4.498464.

| Check | Quantity | Repository | virocon | Difference |
|---|---|---|---|---|
| IFORM, 72 points, same model | Hs over all points | Hs max 12.708 m | same | 5.8e-13 relative (max over points) |
| | Tp over all points | Tp max 16.997 s | same | 4.8e-13 relative |
| ISORM, 180 points | Hs max (Tp there) | not available | 14.440 m (17.102 s) | +13.6 % on IFORM |
| Highest density | Hs max (Tp there) | not available | 13.936 m (16.446 s) | +9.7 % on IFORM |
| Fit, Weibull by moments, 58 440 sea states | Hs max on the fitted IFORM contour | 12.575 m with virocon's coefficients | fit in 0.02 s | −1.05 % on the known model |
| | Tp max | 17.085 s | | +0.52 % |
| Fit, all MLE | Hs max | 12.654 m | fit in 0.32 s | −0.43 % |
| | Tp max | 17.131 s | | +0.79 % |

Table 8. virocon 2.4.0 against `iform_contour_hs_tp`. Fit rows draw a seeded 20-year sample (seed 20261229) from the known model, fit it with virocon's DNV-form model (`get_DNVGL_Hs_Tz` functional forms, 0.5 m Hs intervals) and pass the fitted coefficients to the repository IFORM function. Times are wall-clock on the 4-CPU sandbox; the virocon IFORM contour took 0.7 ms and the highest-density contour 6.3 s.

Findings:

- The IFORM agreement checks two implementations of one Rosenblatt mapping; it does not validate the joint model.
- ISORM and the highest-density contour enclose total probability 1 − alpha, whereas IFORM's alpha is a marginal exceedance per sea state (Mackay and Haselsteiner 2021). The 9.7 % to 13.6 % larger Hs is a definition difference. A report should name the contour method and its exceedance definition with the design sea state.
- The fitted conditional-mean coefficients differ from the known ones (a0 0.623 against 0.5, a1 1.081 against 1.2), yet the contour extremes stay within 1.05 % in Hs and 0.79 % in Tp. The coefficients are correlated; compare contours, not coefficients.
- virocon maps the circle through `norm.cdf`, which loses tail precision at large beta; the repository uses `norm.logsf`. Keep the repository IFORM as the reference and use virocon for fitting and for the other contour methods.
- Direct-sampling contours ran once in a scratch run (Hs max 12.718 m, 52 s with the default sample size). They are left out of the pilot because the default sample is too slow for a test.

### Sources

- PyPI JSON metadata for virocon, openfast-io, pyextremes, wisdem, floris, pyMAP, mapsys, wecopttool and the packages in Table 1, read on 29 Dec 2026.
- virocon: https://github.com/virocon-organization/virocon and https://pypi.org/project/virocon/2.4.0/.
- A. F. Haselsteiner et al. (2021), A benchmarking exercise for environmental contours, preprint, Table 1: https://www.lancaster.ac.uk/~jonathan/CntCmp21.pdf.
- E. Mackay and A. F. Haselsteiner (2021), Marginal and total exceedance probabilities of environmental contours, *Marine Structures* 75, https://doi.org/10.1016/j.marstruc.2020.102863.
- openfast-io: https://pypi.org/project/openfast-io/.
