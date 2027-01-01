# Morison wave and current load lookup table (P14 module 19)

**Answer.** The published run covers **106,691 cells** in 12 tables. **One pair breaks an invariant**. Near breaking, the order-18 stream function gives a lower inertia shear for the taller wave (#6382). The table flags the higher wave. The pile table passes every check after #6539 separated the shear and moment peaks.

| Issue | State | Function | What breaks | Breaks |
|---|---|---|---|---:|
| #6374 | closed | `wind_energy.waves.morison_pile_load` | Fixed by #6539. Peak shear agrees with the `wave_loads` Airy solution within 0.054 % at all 7,623 unrefused cells. The previous calculation used the moment phase and failed 4,096 checks at 3,577 distinct cells. | 0 |
| #6375 | closed | `morison_pile_load` | Fixed by #6612: Gauss quadrature on panels that follow exp(kz) replaced the 80-point trapezoid rule over depth. The pile moment agrees with `wave_loads` to 0.07 % or better at every cell (it differed by more than 0.5 % at 421 cells before the fix). | 0 |
| #6382 | closed | `wave_loads` stream function, order 18 | Not converged near breaking: the inertia-only shear falls from 103.704 to 103.431 kN between H 27.5 and 30 m (T 13 s, d 50 m, 1 m/s current; H/H_b 0.912 and 0.995). The module now issues `StreamFunctionOrderWarning` for the 30 m wave, and the table flags that cell `order_warning`; the order-18 value is unchanged. | 1 |
| #6376 | closed | `morison_pile_load` | Fixed: it now refuses NaN, zero, negative and boolean inputs, and H >= 2d. The 99 `pile` cells at H >= 2d are flagged `pile_refused` and hold NaN loads. | 0 |
| #6377 | closed | `wave_loads.theory.StreamFunctionWave` | Fixed: a singular Jacobian near breaking now raises the documented `RuntimeError`. All 106 member and 112 elevation cells that fail to converge record `RuntimeError`. | 0 |
| #6378 | closed | `morison_member_load`, `AiryWave`, `hydrodynamic_loads` | Fixed: booleans are refused. All 20 input probes now raise `ValueError`. The cell functions of this module refuse booleans too. | 0 |

**Rebuild sensitivity.** A separate run found three more decreases on one `member_u1p5` pair at T = 13 s, d = 15 m and current = 1.5 m/s. From H = 10 to 11 m, drag shear fell from 525.656 to 461.053 kN, drag moment from 7,652.39 to 7,083.28 kN·m and rough shear from 556.084 to 532.816 kN. Both nodes carried `order_warning`. At H = 10.5 m, the midpoint drag shear of 493.354 kN was 15.27 % below the direct order-36 result of 582.245 kN. The lookup marks even a uniform order warning as untrusted. Check convergence at higher orders before using those loads.

In the published run, the three invariants hold in the `wave_loads` tables apart from the single #6382 pair:

- Inertia scales with D² and drag with D, exactly. This was checked at 0 breaks in the `coeff`, `pile` and `instant` tables.
- A larger wave never lowers the total peak load or the drag-only peak.
- The peak total load is at least the peak of each term.

The Deckhand tool `morison_pipe_loads` gives the same value as the table at all 96 values of 24 nodes. No module code is changed.

## What is swept

Every cell calls the module code. The lookup code repeats no load formula.

| Table | Cells | Function | Axes (range) | Fixed |
|---|---:|---|---|---|
| `member_u0`, `_u0p5`, `_u1`, `_u1p5`, `_u2` | 3,960; 3,990; 3,960; 3,960; 3,990 | `wave_loads.loads.morison_member_load`. The wave is built by the module's chain: Doppler `apparent_period`, chart `select_theory`, then `make_wave` (Airy with Wheeler stretching, or stream function of order 18), as in `wave_loads.codes.evaluate`. | height 1–30 m, period 4–20 s, depth 10–300 m | D 1 m; uniform (slab) following current 0, 0.5, 1, 1.5 or 2 m/s; ρ 1025 kg/m³ |
| `coeff_reference`, `coeff_shallow`, `coeff_airy_none` | 2,464; 2,475; 2,448 | `morison_member_load` | diameter 0.1–8 m, Cd 0–2, Cm 0–2.5 | sea state: the module's reference case (H 18.6 m, T 12.6 s, d 100 m, 1 m/s); H 6 m, T 8 s, d 15 m, 0.5 m/s; H 2 m, T 16 s, d 300 m, Airy to still water level |
| `elevation_u0`, `elevation_u1` | 7,840; 7,722 | `wave_loads.loads.line_load`, largest of 360 phases with the point wet | z/d −1 (seabed) to 0 (still water), height 1–25 m, period 5–18 s, depth 20–200 m | D 1 m; current 0 or 1 m/s |
| `pile` | 7,722 | `wind_energy.waves.morison_pile_load`: total, drag only and inertia only; beside it `morison_member_load` on the same Airy wave | height 1–20 m, period 4–20 s, depth 10–200 m, diameter 0.5–6 m | Cd 1, Cm 2 (the function's defaults) |
| `instant` | 56,160 | `subsea.on_bottom_stability.simplified.hydrodynamic_loads`, the function the Deckhand tool is ported from | diameter 0.05–3 m, velocity −4 to 4 m/s, acceleration −5 to 5 m/s², Cd 0–2, Cm 0–3.29, Cl 0–1.5 | ρ 1025 kg/m³ |

Columns of the member and elevation tables come in four coefficient pairs:

- `drag`: Cd 1, Cm 0.
- `inertia`: Cd 0, Cm 1.
- `smooth`: Cd 0.65, Cm 1.6.
- `rough`: Cd 1.05, Cm 1.2.

The smooth and rough pairs are the module's API RP 2A-WSD / ISO 19902 register values. Drag and inertia peak at different phases, so a pair is not the sum of the single-term columns.

Current is a separate table, not an axis. Each cell solves its own stream-function wave, which takes 0.1 to 0.4 s, so splitting by current let five tables build in parallel. The module's current profiles accept only speeds >= 0, so an opposing current is outside its support.

## How to read the table

- **Build.** `python scripts/lookup/build_morison_table.py --workers 4` rebuilt the 12 tables in 1,417.7 s (23.6 minutes). A separate `build_one` run refreshed the instantaneous accuracy sample after the signed-force fix. The two instantaneous CSVs were byte-identical. The `--reuse` check covered all tables. The default is 12 workers. The script sets one BLAS thread per process (`OMP_NUM_THREADS`, `OPENBLAS_NUM_THREADS` and `MKL_NUM_THREADS` default to 1); with the default thread pool on a loaded machine one cell ran about 6 times slower. It writes the tables (CSV, metadata JSON and Parquet when PyArrow is available) and their violation lists to `reports/lookup/morison/`, which git ignores, and writes `docs/lookup/morison/summary.json`. `--reuse` re-checks tables that are already built. The cell counts, solver failures, order warnings and accuracy figures here are those of the published build. The stream function near breaking and the capped refinement react to last-bit floating-point differences, so a rebuild on other hardware can choose slightly different refined grids (the second reader's rebuild gave 106,839 cells: `member_u1p5` 3,990 and `elevation_u1` 7,840). The published summary records the results of this build.
- **Flags.**
  - `breaking`: H >= H_b at the apparent period. These cells hold NaN loads.
  - `stream_function`: the chart chose the stream function.
  - `no_convergence`: the stream function failed; `solver_error` names the exception (`RuntimeError`, as documented). `summary.json` counts these cells by type in `solver_error_cells`.
  - `order_warning`: the stream function converged, but its series is not converged in the order: `|E_N|/|E_1|` is above the module's `ORDER_TAIL_LIMIT` (1e-3), where the module issues `StreamFunctionOrderWarning` (#6382). There are 413 such member cells and 197 elevation cells. The loads are kept for diagnosis. Any contributing order warning makes the lookup untrusted.
  - `pile_refused`: `morison_pile_load` refused the cell (H >= 2d, #6376). These cells hold NaN loads.
  - `diffraction`: D/L > 0.2. No cell of the three sea states reaches it.
  - `beyond_linear`: a `pile` cell outside the chart's linear region. The pile function is Airy only.
- **Refinement.** The tool inserts midpoints when the breaking, theory, convergence, diffraction, linearity or pile refusal flag changes, or when adjacent outputs differ by more than the following tolerances. The order warning affects lookup trust but does not trigger refinement by itself.
  - log10 of the rough-pair shear by 0.04 in `member`, and log10 of the rough-pair force in `elevation`;
  - the combination factor (total over the larger single term) by 0.01 in `coeff`;
  - log10 shear by 0.04 in `pile`;
  - drag by 50 N/m in `instant`.

  Every table reached its cell cap after one or two passes, so the breaking and theory boundaries are resolved only to the first midpoints.
- **Accepted inputs.** `morison.lookup_load(table, outputs, **point)` and the cell functions take `int`, `float` and NumPy integer or floating scalars (`np.int32` included). With `ValueError` they refuse:
  - booleans (`numpy.bool_` included), `None`, text, `Decimal` and complex values;
  - other NumPy scalars, such as `numpy.timedelta64` (a NumPy integer subclass, so `float()` would give its raw count) and `numpy.datetime64`;
  - NaN and infinity;
  - H, T, d or D at or below 0, a negative Cd, Cm or Cl, and z/d outside [−1, 0] (seabed to still water level).

  Grid overrides may name only swept axes and must supply numeric sequences. Mappings and byte strings are rejected. The lookup checks elevation limits, grid bounds and fixed values at the supplied precision. It refuses nonzero inputs that round to zero in a Python float. A fixed case name must be a string. The cells reject overflow in calculated loads. At Cd = Cm = 0 the pile shear and moment are zero and the logarithm of shear is undefined. A key the table does not sweep is refused unless it is a fixed input at its fixed value. So `current_m_s=1.5` on `member_u0` is refused, and `current_m_s=0` is accepted. A numeric fixed input passes the same type and finiteness checks as a swept one, so `current_m_s=numpy.timedelta64(0)` on `member_u0` is refused, although its raw count is 0. An output name the table does not hold raises `KeyError`. A result has `trusted = False` outside the grid, across a flag edge (such as a change of theory or `order_warning`), or when any contributing corner has a NaN for a requested output. For such a point, call the cell function directly.
- **Interpolation error.** These come from 150 random points per output, compared with a direct call:

  | Table | Output | Median | 90th percentile | Max |
  |---|---|---:|---:|---:|
  | `member_*` | rough-pair shear | 0.24–1.1 % | 0.96–3.3 % | 2.9–8.4 % |
  | `member_*` | rough-pair moment | 1.0–1.3 % | 1.8–2.6 % | 4.0–6.3 % |
  | `coeff_*` | total shear | 0.4–2.8 % | 2.3–11 % | 28–35 % |
  | `instant` | total horizontal force | 0 % | 0 % | 0 % |
  | `pile` | shear | 1.55 % | 3.68 % | 12.23 % |
  | `elevation_*` | rough-pair force | 5.3–9.9 % | 18–72 % | 47 % to 28 times |

  The errors are taken over trusted points only. In the member tables 85 to 109 of the 150 points per output are trusted, and in the elevation tables 102 and 110; the remaining points cross a flag edge or use a NaN corner. The `untrusted` count includes both cases. The elevation tables are review tables. The local force changes by decades with z in deep water and switches between wet and dry near still water level, so take their values from a direct call. For `instant`, linear interpolation in velocity or diameter can reverse the signed horizontal force. At trusted points between nodes on either axis, `lookup_load` calls `instant_cell` for the requested values.
- **Deep water.** The Doppler shift uses the uniform current directly. Member integration uses 64 Gauss points in each depth panel. Panel edges sit 4, 8, 16 and 32 decay lengths (1/k) below the surface, so near-surface drag is resolved at any kd, with no upper limit on kd. At H = 0.01 m, T = 0.5 s, d = 4,200 m and D = 0.05 m (kd = 67,631), the Wheeler crest drag is ρgDa²/4 · (1 + a/d) = 0.003141196318 N from both solvers.
- **Peaks.** `morison_member_load` refines each peak from 360 phases by a bounded search. The pile solver samples 144 phases. At H = 2 m, T = 8 s, d = 30 m and D = 1 m, peak shear is 15.192 kN at 272.5° (`shear_phase_deg`) and peak moment is 281.621 kN m at 277.5° (`phase_deg`). The instantaneous table has no phase sweep. The elevation peaks are the largest of 360 sampled phases, so their monotone and term checks allow 1e-4 for sampling (1 − cos 0.5° ≈ 3.81e-5). In addition, the elevation H checks allow 1e-6 N/m absolute: at the seabed in deep water, stream-function drag is round-off of about 1e-25 N/m, and without that allowance one such pair counted as a break.

## Invariants

| Table | Invariants |
|---|---|
| `member_*` | Each of the 8 load columns non-decreasing in H. Smooth and rough shear and moment at least Cd × drag-only and Cm × inertia-only. Loads finite unless breaking or not converged. A failing stream function raises `RuntimeError` (0 breaks since #6377). |
| `coeff_*` | Drag ∝ D and ∝ Cd; inertia ∝ D² and ∝ Cm (shear and moment). Total at least each term. Total non-decreasing in D, Cd and Cm. No NaN. |
| `elevation_*` | Each of the 4 columns non-decreasing in H. Smooth and rough at least Cd × drag and Cm × inertia. Loads finite unless breaking or not converged. A failing stream function raises `RuntimeError`. |
| `pile` | Drag ∝ D, inertia ∝ D² (shear and moment). Shear, moment, drag and inertia non-decreasing in H. Total at least each term (shear and moment). Moment and shear within 0.5 % of `wave_loads` Airy (refused cells excepted). Loads finite unless refused, and refused only at H >= 2d. |
| `instant` | Drag ∝ D and ∝ Cd; inertia ∝ D², ∝ Cm and ∝ a; lift ∝ D and ∝ Cl. Drag = (ρ/2) Cd D \|U\| U, with the sign of U. Lift >= 0. Total = drag + inertia. No NaN. |

`summary.json` lists the checks per invariant and the breaks per table. `KNOWN_BREAKS` in `digitalmodel.lookup.morison` maps each invariant broken in the published run to its issue, and the tests require every break to be in that map.

## Hand calculations

Each hand value is a closed form, with k solved independently by Newton iteration of ω² = g k tanh(kd), g = 9.80665 m/s². Each was compared with the table node.

| Cell | Table node | Hand formula | Hand | Table |
|---|---|---|---:|---:|
| H1 drag | `instant` D 0.4239 m, U 1 m/s, a 0.5 m/s², Cd 0.7, Cm 3.29, Cl 0.9 (Deckhand example) | 0.5 ρ Cd D \|U\| U | 152.074125 N/m | 152.074125 |
| H1 inertia | same | ρ Cm (π/4) D² a | 237.961382 N/m | 237.961382 |
| H1 lift | same | 0.5 ρ Cl D U² | 195.523875 N/m | 195.523875 |
| H2 | `coeff_airy_none` D 1 m, Cd 0, Cm 1.6 | inertia shear ρ Cm (πD²/4) g (H/2) tanh kd | 12.629470 kN | 12.629470 |
| H3 | `coeff_airy_none` D 2 m, Cd 1.05, Cm 0 | drag shear 0.5 ρ Cd D (ω a / sinh kd)² (sinh 2kd / 4k + d/2) | 5.285146 kN | 5.285146 |
| H4 | `coeff_airy_none` D 1 m, Cd 0, Cm 2 | inertia moment ρ Cm (πD²/4) ω² a / sinh kd × (d sinh kd / k − (cosh kd − 1)/k²) | 3,750.0668 kN m | 3,750.0668 |
| H5 drag | `elevation_u0` z/d −1, H 2 m, T 18 s, d 200 m (linear) | 0.5 ρ Cd D (ω a / sinh kd)², at the seabed (Wheeler maps the seabed to itself) | 1.646408 N/m | 1.646408 |
| H5 inertia | same | ρ Cm (πD²/4) ω² a / sinh kd | 15.927328 N/m | 15.927328 |
| H6 | `pile` H 2 m, T 8 s, d 100 m, D 1 m | inertia amplitude ρ Cm (πD²/4) g (H/2) tanh kd, Cm 2 | 15.789247 kN | 15.789247 |

Here a = H/2. Against the table nodes, the largest relative difference is 3.33e-16 (H3). The table node and a direct call agree exactly. Before #6375 was fixed, the same closed forms showed that `morison_member_load` was right to 1e-13 in the deep-water cells and the old `morison_pile_load` was high; since #6612 `morison_pile_load` gives the closed-form inertia shear (7.894678 kN at H 1 m, T 4 s, d 200 m, D 1 m).

## Deckhand tool

`morison_pipe_loads` ports `hydrodynamic_loads`. It was captured at 24 `instant` nodes from `https://www.aceengineer.com/api/mcp` (code commit c6f946f9, 23 Dec 2026), and its responses are stored in `tests/lookup/data/morison_deckhand_cells.json`. All 96 values (drag, inertia, total and lift) equal the table to the last bit. Every response carries the tool's standing warning that a single sample cannot establish cycle peaks. The tool's schema refuses booleans; since #6378 the Python function does too. The other wave-related Deckhand tools do not port the functions swept here: `wave_number` ports `hydrodynamics.diffraction.long_wave_limits.wavenumber`, and `current_drag` ports `current_loads`.

## Sources

Only values are quoted, not text of any standard.

| Value | Status | Sources read |
|---|---|---|
| Morison load per metre, 0.5 ρ Cd D \|u\| u + ρ Cm (πD²/4) a | confirmed | DNV-RP-C205 (October 2010) 6.1.2, p. 52, from DNV's own PDF (rules.dnv.com): an inertia term proportional to acceleration plus a drag term proportional to velocity squared. MIT OpenCourseWare 13.42 (2004), A. H. Techet, "Morrison's Equation", eq. 3.1, gives the same form term by term. TU Delft OpenCourseWare Module 4b gives the per-unit-length form. [OpenFAST HydroDyn](https://github.com/OpenFAST/openfast/blob/main/modules/hydrodyn/src/Morison.f90) independently gives the same terms for a fixed circular member with Cm = Ca + Cp. |
| g = 9.80665 m/s² | confirmed | NIST CODATA value of the standard acceleration of gravity (exact); BIPM, 3rd CGPM (1901) Declaration 2, 980.665 cm/s². |
| Depth-limited breaking H_b <= 0.78 d | indirect | DNV-RP-C205 (2010) 3.4.6.2 and USACE CEM II-4 p. II-4-3 per the [source register](../../standards/code-provision-source-check-pipelines-risers-hydro-mooring.yaml), `wave.module.breaking_depth_ratio`. Direct verification in this review was not established. |
| Miche limit H_b = 0.142 L tanh kd | indirect | DNV-RP-C205 (2010) 3.4.6.1 and USACE CEM II-1 eq. II-1-72 per the same register, `wave.module.breaking_miche`. Direct verification in this review was not established. |
| Linear dispersion ω² = g k tanh kd, Airy kinematics and Wheeler stretching | confirmed | [OpenFAST SeaState, Waves.f90](https://github.com/OpenFAST/openfast/blob/main/modules/seastate/src/Waves.f90) implements dispersion, the cosh/sinh depth factor and the Wheeler coordinate map. |
| Instantaneous lift | assumed | The module uses the velocity squared with Cl supplied by the caller. Independent confirmation of this lift model for a specific pipe was not established. |
| API RP 2A-WSD / ISO 19902 Cd 0.65 and 1.05, Cm 1.6 and 1.2 | assumed | The module's register (`wave_loads/data/wave_basis_register.yml`, status "to verify"). Of the reports it cites, only the CSI SAP2000 help page could be read here, and it gives the numbers. |
| ρ 1025 kg/m³ | assumed | Module default. |

Screening result. Verify with a qualified engineer before use.
