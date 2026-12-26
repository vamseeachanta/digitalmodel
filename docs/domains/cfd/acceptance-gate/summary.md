# CFD acceptance gate (#5909): summary

**Answer.** One gate now decides whether a CFD case may report a result: `digitalmodel.solvers.openfoam.acceptance_gate`, with four checks. The gate was applied to stored records only. No CFD case was run.
- **mesh_topology cavity, hex meshes: verified, not validated.** The balance, grid and range-guard checks pass, and the cavity agrees with the de Vahl Davis (1983) benchmark within 2 u_val. That benchmark is itself an extrapolated numerical solution, so the comparison is a code-to-code verification. It is not evidence about physical model error, and no experiment was compared.
- **HT-01 tall cavity: rejected.** Its three grids give no positive observed order for the Nusselt number, so no GCI can be formed. The comparison with the reference Nu of 5.85 is therefore withheld.
- **DC-07b cooler boundary (PR #5882): rejected,** as required. 8 of 8 runs fail the 1.0 % heat balance, by -1.11 % to -29.64 %. Its grid study and its comparisons are withheld.

## The four checks

| # | Check | What passes | Source of the rule |
|---|---|---|---|
| 1 | Balance closure | \|out − in\| / in is within the limit for the case type. The balance is recomputed from its terms, and a recorded balance that disagrees with them is refused. A failed run is kept as a failed diagnostic and never used in checks 2 and 3. | Limits per case type, each with its source: natural-convection cavity 0.5 % (HT-01 case.yaml), room airflow 1.0 % (DC-07b case.yaml). A case type with no stated limit, or a limit that is not finite and ≥ 0, fails. |
| 2 | Three-mesh GCI | Monotone convergence and a positive observed order p, which is always reported. The fine-grid GCI uses Fs = 1.25 (eq. 7). The gate allows larger safety factors. u_num is the GCI with p capped at the scheme's formal order. The check warns when r < 1.3 or p is above the formal order. Oscillatory, diverging or missing grid studies fail, and so does a GCI that is not finite (a fine-grid value of 0). Each of the three meshes names its own run, and that run must pass check 1. | Celik et al. (2008), J. Fluids Eng. 130, 078001, eqs. 1 (3-D h) and 2 (2-D h), through the repo's `digitalmodel.verification.grid_convergence` |
| 3 | V&V 20 comparison | E = S − D and u_val = √(u_num² + u_input² + u_D²) are stated per quantity. S is the fine-grid value that u_num belongs to. Each reference states its kind. Against an experiment, the model error is estimated to lie in E ± k u_val, assuming independent error sources; this is an estimate, not a guaranteed bound. Against a numerical benchmark, the same interval bounds only the difference from that benchmark, and the check is "verified (not validated)". Every uncertainty must be stated, and the comparison is withheld when there is no u_num. An optional required accuracy, finite and ≥ 0, fails when \|E\| + k u_val exceeds it. Every grid quantity is compared, or is named a diagnostic and kept out of the verdict. | ASME V&V 20-2009 |
| 4 | Range guard and baseline | A surrogate or table query lies inside the training range of every input it was trained on. A missing input, or one it was never trained on, also refuses the query. Flag mode warns `OUTSIDE TRAINING RANGE` and marks the answer. The surrogate's value is compared only with the full solver at the same point. The gate takes that value from the case's own fine-grid record of the named quantity, and the query must be the point the case ran at. An out-of-range query, a missing point or a quantity marked as a diagnostic withholds the baseline comparison. | #5909 item 4 |

The verdict is **accepted** only when no check fails or is withheld and every comparison is against an experiment. It is **verified** when the only comparisons are against numerical benchmarks, and **rejected** otherwise, including a case that compares some quantities with experiments and others with numerical benchmarks. A check that does not apply (no surrogate) is n/a.

## Verdict on each case

| Case | Verdict | 1 Balance | 2 Grid | 3 Validation | 4 Range guard |
|---|---|---|---|---|---|
| mesh_topology cavity (hex), `docs/api/cfd/cases/mesh_topology` | **verified, not validated** | pass: 3 runs, at most 0.023 % (limit 0.5 %) | pass: Nu_avg p 1.80 with GCI 0.27 %; u_max p 1.89 with GCI 0.078 %; v_max p 1.99 with GCI 0.24 %. These match the stored gci.json. | verified, not validated: against the de Vahl Davis numerical benchmark, E = 0.0097 (Nu), 0.039 (u_max) and −0.121 (v_max). Each is inside 2 u_val, so the cavity agrees with the benchmark within the comparison uncertainty. No physical model-error conclusion is drawn. | pass: the de Vahl Davis table, queried at the case's own point (Ra 1e5 from cavity/case.py, aspect ratio 1), is 0.21 % from this case's fine-grid Nu_avg (limit 1 %) |
| HT-01 tall cavity, driver `ht01_tall_cavity.py` | **rejected** | pass: 3 runs, at most 0.20 % (limit 0.5 %) | **fail**: Nu is 4.68293, 4.67133 and 4.66165, fine to coarse. The change grows with refinement (r21 1.24, r32 1.26), so there is no positive observed order. | withheld: no u_num. For information only: E = 4.683 − 5.85 = −1.17 (−19.95 %). | n/a |
| DC-07b cooler boundary, PR #5882 at `069156064` | **rejected** | **fail**: 8 of 8 runs. cooler_balance: −2.67, −7.88 and −29.64 % at 4000 iterations; −2.64 and −3.86 % at 8000. log_load: −1.23, −1.11 and −4.99 %. The limit is 1.0 %. | withheld | withheld | n/a |

The range guard was also tested against HT-01. HT-01's Rayleigh number (8.4e5) lies inside the square-cavity table (1e3 to 1e6), but its aspect ratio of 28.7 does not (the table is trained at 1). The guard refuses the query. A one-input table would have answered it, smoothly and wrongly.

Full records: `verdicts.json`. Tables: `verdicts.md`. To rebuild both: `python scripts/cfd/apply_acceptance_gate.py`.

## Local choices (not from a standard)

- u_num is the fine-grid GCI itself, with no expansion factor. This is a conservative choice.
- For the de Vahl Davis benchmark values, u_D is 0.5 % of D and u_input is 0. The cavity verdict does not depend on u_D: |E| < 2 u_num for all three quantities.
- u_val treats u_num, u_input and u_D as independent. The gate requires a finite coverage factor k ≥ 2 for experiments and benchmarks. Each stored comparison uses k = 2. A smaller factor would narrow the interval and could make a case pass its required accuracy. The interval estimates the range of the error.
- The table and the solver must agree within 1 %.
- A recorded balance must match its terms within 0.005 percentage points.

## Not done here

- The CFD drivers do not yet call `gate()` when they write results.json. The #4836 report should then read the gate record. This needs a follow-up, one driver at a time.
- The gate is not applied to the other cases in `docs/api/cfd/cases/`.
