# P15: pyGCS matched cases for the three-grid GCI

Batch c158, 23 December 2026. Pilot P15 (decision 28 December 2026). Feeds the mesh machine plan (`docs/domains/fea/mesh-machine-plan.md`, #5585) and follows the OpenFOAM frontier report (`docs/oss-landscape/openfoam-frontier.md`, #5771).

## Answer

**Keep ours.** `digitalmodel.verification.grid_convergence` agrees with pyGCS 1.1.1 on 9 of 16 matched cases. Only 5 of the 9 are agreement on finite numbers (cases 1, 4, 5, 7 and 13). In the other 4 (cases 9, 10, 11 and 15) both refuse: digitalmodel raises `GridConvergenceError`, and pyGCS raises a named exception inside its own order iteration. The test checks the exact exception and the pyGCS function that raised it, so an adapter error cannot count as agreement.

In 6 of the 7 disagreements the repository value is the correct one. It reproduces Celik et al. (2008) Table 1 (order, extrapolate and GCI in all three columns), the exact order of a manufactured solution, and Celik Eq. (3) to a residual below 1e-9. pyGCS gives the wrong order on 4 of the 5 cases with r21 ≠ r32 (cases 2, 3, 6 and 8). On case 1 it agrees, because both orders round to 1.5340. It also returns an order for a divergent monotone triplet (case 12) and for equal differences (case 14). The seventh disagreement (fine value 0, case 16) is a repository false pass. Neither implementation can form a relative GCI. The repository returns NaN, and the OpenFOAM convergence guard then reports PASS (#5967, open at this head).

For the mesh machine, `digitalmodel.verification.grid_convergence` should be called directly; pyGCS should be neither adopted as the calculator nor wrapped. pyGCS should remain what #5769 made it, an optional comparator. It is reliable as a cross-check on equal-ratio triplets only.

The search for other repository convergence code found three more copies of the procedure. They replace unequal ratios by a mean ratio (#5968) and have input-handling defects (#5969, #5970, #5971). These copies, not the canonical function, are where the repository's errors sit.

## Repository convergence code found

| Location | What it computes | Own arithmetic |
|---|---|---|
| `src/digitalmodel/verification.py`, `grid_convergence`, `mesh_independence` | p (unequal-ratio bisection; Celik fixed point when oscillatory), f_ext, GCI fine and medium | yes, canonical |
| `src/digitalmodel/solvers/openfoam/grid_convergence.py`, `convergence_guard.py`; `fea/mesh_machine/convergence.py`; `scripts/cfd/heat_transfer/htlib.py`; `docs/domains/cfd/runs/cav-02-tall-cavity/postprocess.py`; `solvers/openfoam/validation/kcs_step1.py`, `free_surface_closed_form.py`; `resistance_campaign.py`; `scripts/cfd/jbc/reduce_jbc.py` | wrappers of `grid_convergence` | no |
| `src/digitalmodel/solvers/openfoam/validation/referent_free_resistance.py`, `grid_uncertainty` | ITTC classification, p, f_ext, U_G = 1.25·abs(δ_RE) | yes, geometric-mean ratio |
| `docs/domains/cfd/runs/common/study.py`, `uncertainty` (VS-01, HT-02, HT-03, HT-04 reduce scripts) | ITTC classification, p, f_ext, GCI with the order capped | yes, geometric-mean ratio |
| `scripts/cfd/run_sloshing_convergence.py`, `_richardson` | p, f_ext, GCI | yes, arithmetic-mean ratio |
| `src/digitalmodel/solvers/mystran/convergence.py`, `richardson_extrapolation` | two-level f_ext at a given order | yes; matches `grid_convergence` for the given p |

Table 1. Convergence code in the repository.

## Matched cases

Both implementations received the same h (fine to coarse) and f. pyGCS 1.1.1 ran with `grid_size` given directly, `simulation_order` 2 and no Oberkampf correction. "Agree" means p, f_ext and the fine-grid GCI agree to 1e-6 relative, or both refuse.

| # | Case | r21 / r32 | f (fine, medium, coarse) | p, dm | f_ext, dm | GCI fine %, dm | p, pyGCS | f_ext, pyGCS | GCI fine %, pyGCS | Agree | Comparator and correct value |
|---:|---|---|---|---:|---:|---:|---:|---:|---:|---|---|
| 1 | Celik Table 1 col. 1, monotone | 1.500 / 1.333 | 6.063, 5.972, 5.863 | 1.5340 | 6.16850 | 2.1750 | 1.5340 | 6.16850 | 2.1750 | yes | published p 1.53, φ_ext 6.1685, GCI 2.2 %: both |
| 2 | Celik Table 1 col. 2, monotone | 2.000 / 2.143 | 10.7880, 10.7250, 10.6050 | 0.7519 | 10.88010 | 1.0672 | 0.7567 | 10.87936 | 1.0586 | no | published p 0.75, φ_ext 10.8801, GCI 1.1 %: dm |
| 3 | Celik Table 1 col. 3, oscillatory | 2.000 / 2.143 | 6.0042, 5.9624, 6.0909 | 1.5077 | 6.02687 | 0.4720 | 1.4787 | 6.02759 | 0.4870 | no | published p 1.51, φ_ext 6.0269: dm (published GCI 0.5 %: both round to it) |
| 4 | NASA NPARC example | 2.000 / 2.000 | 0.97050, 0.96854, 0.96178 | 1.7862 | 0.97130 | 0.1031 | 1.7862 | 0.97130 | 0.1031 | yes | published p 1.786170, f_ext 0.97130, GCI 0.103083 %: both |
| 5 | f = 1 + 0.1 h², monotone | 2.000 / 2.000 | 1.1, 1.4, 2.6 | 2.0000 | 1.00000 | 11.3636 | 2.0000 | 1.00000 | 11.3636 | yes | exact p 2, f_ext 1: both |
| 6 | f = 1 + 0.2 h^1.7, monotone | 1.500 / 2.000 | 1.2, 1.39846, 2.29460 | 1.7000 | 1.00000 | 20.8333 | 1.7646 | 1.01012 | 19.7791 | no | exact p 1.7, f_ext 1: dm |
| 7 | Oscillatory | 2.000 / 2.000 | 1.0, 1.02, 0.96 | 1.5850 | 0.99000 | 1.2500 | 1.5850 | 0.99000 | 1.2500 | yes | hand: p = ln 3/ln 2, f_ext 0.99, GCI 1.25 %: both |
| 8 | Oscillatory | 1.500 / 2.000 | 1.0, 1.02, 0.96 | 1.7879 | 0.98121 | 2.3484 | 1.7939 | 0.98130 | 2.3373 | no | Celik Eq. (3), s = −1, fixed point 1.78788: dm |
| 9 | All equal | 2.000 / 2.000 | 1, 1, 1 | refused | | | ZeroDivisionError | | | yes | no order |
| 10 | Coarse pair equal | 2.000 / 2.000 | 1.1, 1.0, 1.0 | refused | | | ValueError (log domain) | | | yes | no order |
| 11 | Fine pair equal | 2.000 / 2.000 | 1.0, 1.0, 1.1 | refused | | | ZeroDivisionError | | | yes | no order |
| 12 | Divergent, monotone | 2.000 / 2.000 | 1.0, 1.1, 1.15 | refused | | | 1.0000 | 0.90000 | 12.5000 | no | differences grow with refinement; no order: dm |
| 13 | Divergent, oscillatory | 2.000 / 2.000 | 1.0, 1.1, 1.05 | 1.0000 | 0.90000 | 12.5000 | 1.0000 | 0.90000 | 12.5000 | yes | ITTC R = −2, divergent; both return Celik Eq. (3) as printed (absolute value); dm flags it oscillatory and the guard returns NOT_ESTABLISHED |
| 14 | Equal differences (p = 0) | 2.000 / 2.000 | 1.0, 1.1, 1.2 | refused | | | 3.2e-15 | −4.5e13 | 5.6e15 | no | no order: dm |
| 15 | NaN value | 2.000 / 2.000 | 1.0, nan, 0.9 | refused | | | TypeError | | | yes | no order |
| 16 | Fine value 0 | 2.000 / 2.000 | 0.0, 0.01, 0.04 | 1.5850 | −0.00500 | nan | ZeroDivisionError | | | no | relative GCI undefined; dm returns NaN, guard reports PASS: repository false pass, #5967 |

Table 2. Matched cases, digitalmodel (dm) against pyGCS 1.1.1. pyGCS raises every exception named in the table inside `__find_apparent_order_iteratively`, except case 16, where it is raised in `__calculate_relative_normalised_error`. Celik et al. (2008) Table 1 uses 2-D grids of 18 000, 8 000 and 4 500 cells (column 1) and 18 000, 4 500 and 980 cells (columns 2 and 3), h = N^(−1/2).

Celik Eq. (3) defines p implicitly: p ln r21 = |ln|e32/e21| + q(p)|, with q(p) = ln((r21^p − s)/(r32^p − s)) and s = sign(e32/e21). The residual of that equation at each returned order is shown below. It is the comparator wherever r21 ≠ r32.

| Case | Residual at p, dm | Residual at p, pyGCS |
|---|---:|---:|
| 1, Celik col. 1 | −3.9e-13 | 2.0e-08 |
| 2, Celik col. 2 | 4.8e-14 | 3.5e-03 |
| 3, Celik col. 3 (s = −1) | 5.2e-12 | −2.2e-02 |
| 6, manufactured p 1.7 | −6.5e-13 | 3.8e-02 |
| 8, oscillatory (s = −1) | 2.5e-11 | 4.0e-03 |

Table 3. Celik Eq. (3) residuals at the order each implementation returned (cases 1, 2, 3, 6 and 8, the five with r21 ≠ r32). Every digitalmodel residual is round-off, |residual| < 1e-9. In case 6 digitalmodel returns p = 1.69999999999890, so its residual is −6.5e-13. The residual at the exact manufactured order 1.7 is a separate calculation and gives −4.4e-16.

The 7 disagreements have three causes. The first two are in pyGCS 1.1.1 (`pyGCS/GCI.py`) and the third is in the repository:

- Cases 2, 3, 6 and 8: the fixed-point stopping test `eps = residual/norm` has no absolute value, so iteration stops as soon as the residual changes sign. The order is off by up to 3.8 % (case 6). On the oscillatory cases 3 and 8, the sign function also maps a negative e32/e21 to 0 rather than −1. In case 8, starting at p = 2, pyGCS (s = 0) iterates 1.290489 then 1.793895 and stops. Celik's s = −1 gives 1.647070 then 1.878493, and the fixed point is 1.787885. Both defects were noted in #5769. The Celik Table 1 columns 2 and 3 are new evidence of them. Case 1 also has r21 ≠ r32 (1.5 and 4/3), but there both orders round to 1.5340 and agree to 1e-6.
- Cases 12 and 14: the absolute value in Eq. (3) turns a divergent triplet into a positive order, and pyGCS has no divergence check. For case 14 the result is a GCI of 5.6e15 %. A start value equal to the root raises `ZeroDivisionError` (norm 0), seen while building case 7 (f = 1.0, 1.02, 0.94). The calculator does not refuse every divergent triplet. For case 13 (ITTC R = −2) `grid_convergence` returns the same diagnostics as pyGCS, and it is the OpenFOAM guard that rejects them.
- Case 16 is a repository false pass. pyGCS raises `ZeroDivisionError`. digitalmodel returns NaN, and the guard reports PASS because the comparison NaN > 1 is false (#5967, open at this head).

## Other repository copies against the same cases

| Case | Comparator | `grid_convergence` | `referent_free_resistance.grid_uncertainty` | `runs/common/study.py` | `run_sloshing_convergence._richardson` |
|---|---|---|---|---|---|
| 1, Celik col. 1 | p 1.53, GCI 2.2 % | 1.534, 2.175 % | 0.521, 9.485 % | 0.521, 9.485 % | 0.518, 9.485 % |
| 6, manufactured p 1.7 | p 1.7, GCI 20.833 % | 1.700, 20.833 % | 2.744, 5.881 % | 2.744, 10.336 % at its default cap `p_theory=2` (order used 2); 5.881 % with the cap lifted (`p_theory=99`) | 2.694, 5.881 % |
| 10, coarse pair equal | no estimate | refused | degenerate | **U 0.0 %** (#5970) | None |
| 12, divergent monotone | no estimate | refused | divergent | divergent | None (was p −1.0, GCI −25.0 % before the #5969 fix) |
| 15, NaN | no estimate | refused | **monotonic, U nan** (#5971) | divergent | None (was p nan before the #5969 fix) |

Table 4. Order and fine-grid uncertainty from each repository copy (bold: defect). `study.py` is called as `uncertainty(h[::-1], f[::-1])` (coarse to fine). Its GCI uses the order capped at `p_theory`, 2 by default. For case 6 the capped GCI is 125 × 0.198460372/[1.2 × (3 − 1)] = 10.336478 %. With the cap lifted (`p_theory=99`) it is 5.880572 %, the value the other mean-ratio copies give. In case 1 the order 0.521 is below the cap, so both settings give 9.484899 %. The mean-ratio copies are defect #5968. The committed run records use one refinement ratio (VS-01 and HT-02 1.5, HT-03 1.414, HT-04 1.3) and no committed record has the state "no change". The sloshing script's three finest grids, 80, 120 and 160 cells per breadth, have r21 = 1.333 and r32 = 1.5.

## Recommendation for the mesh machine

| Option | Verdict | Reason |
|---|---|---|
| Adopt pyGCS as the calculator | no | Wrong order on 4 of the 5 unequal-ratio cases (agrees on case 1 only) and an order for the divergent monotone and equal-difference triplets; last release 1 July 2022 |
| Wrap pyGCS behind a repository interface | no | A wrapper would need its own unequal-ratio solve, sign rule and divergence check, which is `grid_convergence` again; the plan's rule "avoid a second ... GCI implementation" applies |
| Keep ours (`digitalmodel.verification.grid_convergence`) | **yes** | Reproduces Celik Table 1 (3 columns), NPARC and exact manufactured orders. It refuses divergent monotone, degenerate and NaN triplets. It returns diagnostics for divergent oscillatory triplets (case 13), and the guard rejects those. A zero fine value gives a NaN GCI, which the guard passes (#5967) |

Table 5. Options for the mesh machine's convergence adapter (plan step 2).

- The mesh machine's `convergence.py` already calls `grid_convergence`; it should keep doing so. It should treat a non-finite GCI as not established. The guard has the same defect, which is open at this head (#5967).
- Mesh ladders with unequal ratios (for example the plate ladder if a level is added) need the unequal-ratio solve; none of the mean-ratio copies should be reused.
- pyGCS should stay an optional comparator, as in #5769. It is meaningful only where r21 = r32 and the triplet is monotone and convergent, which is where it agreed to round-off here.
- The three mean-ratio copies should be replaced by calls to `grid_convergence` (#5968), which also removes the defects in #5969 to #5971.

## Reproduce

```bash
uv venv "$TMPDIR/p15" && uv pip install --python "$TMPDIR/p15/bin/python" pyGCS==1.1.1 numpy scipy pandas matplotlib pytest pyyaml loguru
PYTHONPATH=src "$TMPDIR/p15/bin/python" -m pytest tests/solvers/openfoam/test_pygcs_matched_cases.py -q
PYTHONPATH=src "$TMPDIR/p15/bin/python" -m pytest tests/solvers/openfoam/test_pygcs_matched_cases.py -q --runxfail  # each of the 7 fails on its assertion
```

Test module: `tests/solvers/openfoam/test_pygcs_matched_cases.py` gives 48 passed and 7 strict xfails (one or more per defect issue) with pyGCS 1.1.1 and Python 3.12. Each xfail is limited to `raises=AssertionError`, with the code under test loaded in a fixture. A missing import (for example scipy, needed by the sloshing script) therefore fails the test or errors in setup instead of counting as an xfail. The module skips without pyGCS, which stays an optional extra (`gci`), not a required dependency. Run alone without pyGCS, pytest exits with code 5 because no tests are collected.

## Limits

- Celik et al. (2008) Table 1 was read from the ASME Journal of Fluids Engineering guide (`jfenumaccuracy.pdf`, PDF p. 9), which reprints the procedure. The article's DOI landing page was not opened. Printed values: column 1 p 1.53, φ_ext 6.1685, e_a 1.5 %, e_ext 1.7 %, GCI 2.2 %. Column 2: p 0.75, φ_ext 10.8801, e_a 0.6 %, e_ext 0.9 %, GCI 1.1 %. Column 3: p 1.51, φ_ext 6.0269, e_a 0.7 %, e_ext 0.4 %, GCI 0.5 %.
- Percentages are printed to one decimal place. Calculated from the printed inputs, column 3 gives e_ext = 100 × (6.026873683 − 6.0042)/6.026873683 = 0.376210 % and GCI = 125 × 0.0418/[6.0042 × (2^1.507691656 − 1)] = 0.472038 %. The pyGCS column 3 GCI (0.487 %) also rounds to 0.5 %. The printed order 1.51 and extrapolate 6.0269 are what separate the two implementations.
- `grid_convergence` does not reproduce every printed digit. Column 2 e_ext = 100 × 0.092103946/10.880103946 = 0.846536 %, which rounds to 0.8 %; Table 1 prints 0.9 %. All other printed values in the three columns round from the calculated ones.
- The matched cases cover the three-grid procedure only. Least-squares (Eça–Hoekstra) uncertainty has no pyGCS counterpart in the 1.1.1 wheel and is not compared here.
- pyGCS 1.1.1 results come from the installed PyPI wheel. The second reader reports that the upstream development branch now returns −1 for a negative sign argument; that was not checked here. These results apply to 1.1.1 only.
- The second reader should confirm the published values and the issue reproductions before the 28 December decision.

## References

- I. B. Celik, U. Ghia, P. J. Roache, C. J. Freitas, H. Coleman and P. E. Raad (2008), "Procedure for estimation and reporting of uncertainty due to discretization in CFD applications", J. Fluids Eng. 130(7), 078001, doi:10.1115/1.2960953.
- ITTC 7.5-03-01-01 Rev. 05, uncertainty analysis in CFD, p. 5 (convergence ratio classification).
- J. W. Slater, NASA NPARC Alliance, "Examining Spatial (Grid) Convergence", www.grc.nasa.gov/www/wind/valid/tutorial/spatconv.html.
- Celik et al. (2008) as reprinted in the ASME Journal of Fluids Engineering guide, www.asme.org/wwwasmeorg/media/resourcefiles/shop/journals/jfenumaccuracy.pdf, Table 1 on PDF p. 9.
- ASME V&V 20-2009 (reaffirmed; ANSI lists R2016, ASME lists R2021), Standard for Verification and Validation in Computational Fluid Dynamics and Heat Transfer (procedure cited, text not reproduced).
- pyGCS 1.1.1, github.com/tomrobin-teschner/pyGCS, MIT licence.
