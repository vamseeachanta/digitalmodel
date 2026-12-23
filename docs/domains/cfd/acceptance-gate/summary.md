# CFD acceptance gate (#5909): summary

**Answer.** One gate now decides whether a CFD case may report a result: `digitalmodel.solvers.openfoam.acceptance_gate`, with four checks and 33 tests. All 33 tests fail against an accept-all stub (commit `12d410817`) and pass against the gate. The gate was applied to stored records only. No CFD case was run.
- **mesh_topology cavity, hex meshes: accepted.** All four checks pass.
- **HT-01 tall cavity: rejected.** Its three grids give no positive observed order for the Nusselt number, so no GCI can be formed. The comparison with the reference Nu of 5.85 is therefore withheld.
- **DC-07b cooler boundary (PR #5882): rejected,** as required. 8 of 8 runs fail the 1.0 % heat balance, by -1.11 % to -29.64 %. Its grid study and its comparisons are withheld.

## The four checks

| # | Check | What passes | Source of the rule |
|---|---|---|---|
| 1 | Balance closure | \|out − in\| / in is within the limit for the case type. The balance is recomputed from its terms, and a recorded balance that disagrees with them is refused. A failed run is kept as a failed diagnostic and never used in checks 2 and 3. | Limits per case type, each with its source: natural-convection cavity 0.5 % (HT-01 case.yaml), room airflow 1.0 % (DC-07b case.yaml). A case type with no stated limit fails. |
| 2 | Three-mesh GCI | Monotone convergence and a positive observed order p, which is always reported. GCI on the fine grid with Fs 1.25. u_num is the GCI with p capped at the scheme's formal order. The check warns when r < 1.3 or p is above the formal order. Oscillatory, diverging or missing grid studies fail. | Celik et al. (2008), J. Fluids Eng. 130, 078001, through the repo's `digitalmodel.verification.grid_convergence` |
| 3 | V&V 20 comparison | E = S − D and u_val = √(u_num² + u_input² + u_D²) are stated per quantity. The model error lies in E ± 2 u_val, and the record says whether \|E\| > 2 u_val. Every uncertainty must be stated, and the comparison is withheld when there is no u_num. An optional required accuracy fails when \|E\| + 2 u_val exceeds it. | ASME V&V 20-2009 |
| 4 | Range guard and baseline | A surrogate or table query lies inside the training range of every input it was trained on. A missing input, or one it was never trained on, also refuses the query. Flag mode warns `OUTSIDE TRAINING RANGE` and marks the answer. The surrogate's value is compared only with the full solver at the same point; a weaker baseline fails. | #5909 item 4 |

The verdict is **accepted** only when no check fails or is withheld. A check that does not apply (no surrogate) is n/a.

## Verdict on each case

| Case | Verdict | 1 Balance | 2 Grid | 3 Validation | 4 Range guard |
|---|---|---|---|---|---|
| mesh_topology cavity (hex), `docs/api/cfd/cases/mesh_topology` | **accepted** | pass: 3 runs, at most 0.023 % (limit 0.5 %) | pass: Nu_avg p 1.80 with GCI 0.27 %; u_max p 1.89 with GCI 0.078 %; v_max p 1.99 with GCI 0.24 %. These match the stored gci.json. | pass: E = 0.0097 (Nu), 0.039 (u_max) and −0.121 (v_max). Each is inside 2 u_val, so no model error is resolved. | pass: the de Vahl Davis table, queried at Ra 1e5, is 0.21 % from this case's fine-grid solver result (limit 1 %) |
| HT-01 tall cavity, driver `ht01_tall_cavity.py` | **rejected** | pass: 3 runs, at most 0.20 % (limit 0.5 %) | **fail**: Nu is 4.68293, 4.67133 and 4.66165, fine to coarse. The change grows with refinement (r21 1.24, r32 1.26), so there is no positive observed order. | withheld: no u_num. For information only: E = 4.683 − 5.85 = −1.17 (−19.95 %). | n/a |
| DC-07b cooler boundary, PR #5882 at `069156064` | **rejected** | **fail**: 8 of 8 runs. cooler_balance: −2.67, −7.88 and −29.64 % at 4000 iterations; −2.64 and −3.86 % at 8000. log_load: −1.23, −1.11 and −4.99 %. The limit is 1.0 %. | withheld | withheld | n/a |

The range guard was also tested against HT-01. HT-01's Rayleigh number (8.4e5) lies inside the square-cavity table (1e3 to 1e6), but its aspect ratio of 28.7 does not (the table is trained at 1). The guard refuses the query. A one-input table would have answered it, smoothly and wrongly.

Full records: `verdicts.json`. Tables: `verdicts.md`. To rebuild both: `python scripts/cfd/apply_acceptance_gate.py`.

## Local choices (not from a standard)

- u_num is the fine-grid GCI itself, with no expansion factor. This is a conservative choice.
- For the de Vahl Davis benchmark values, u_D is 0.5 % of D and u_input is 0. The cavity verdict does not depend on u_D: |E| < 2 u_num for all three quantities.
- The table and the solver must agree within 1 %.
- A recorded balance must match its terms within 0.005 percentage points.

## Not done here

- The CFD drivers do not yet call `gate()` when they write results.json. The #4836 report should then read the gate record. This needs a follow-up, one driver at a time.
- The gate is not applied to the other cases in `docs/api/cfd/cases/`.
