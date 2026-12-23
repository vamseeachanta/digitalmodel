# SALib matched cases (#5770, pilot P15)

**Decision.** Adopt SALib as an optional adapter for Sobol and Morris screening, pinned to SALib 1.5.1 until the numpy 2 migration. Keep the in-house `fatigue_reliability.sensitivity_analysis` as it is, and learn from SALib's quasi-random sampling and total indices. On every matched case SALib reproduces the closed-form or exact-grid value: Sobol S1 and ST to 0.0013 or better, and Morris mu* to 5 % at 5,000 trajectories. SALib 1.6.0 requires numpy >= 2. It cannot be installed beside digitalmodel's `numpy>=1.24,<2` pin without replacing numpy: the overlay installs numpy 2.5.5 and `pyarrow` then fails on import (`_ARRAY_API not found`).

Scope: `scripts/oss_pilots/salib_matched_cases.py` holds the cases and `tests/scripts/test_salib_matched_cases.py` pins them. The test module is skipped when SALib is absent. No engineering number in the repository changes.

## 1. Matched cases

Each case passes the same input to the two codes and checks both against a reference that needs neither SALib nor sampling.

| # | Case | Quantity | Reference | Comparator |
|---|---|---|---|---|
| 1 | Ishigami, a = 7, b = 0.1, x_i ~ U(-pi, pi) | S1, ST | Closed form (Ishigami and Homma 1990; Saltelli et al. 2008, *Global Sensitivity Analysis: The Primer*, sec. 4.9) | SALib `sobol` |
| 2 | Sobol g-function, a = (0, 1, 4.5, 9, 99, 99, 99, 99), x_i ~ U(0, 1) | S1, ST | V_i = 1/(3(1+a_i)^2), V = prod(1+V_i) - 1 (Sobol' 1993; Saltelli et al. 2010, Comput. Phys. Commun. 181) | SALib `sobol` |
| 3 | Cases 1 and 2 | Morris mu*, p = 4, Delta = 2/3 | Exact mean of abs(EE) over every Morris grid pair and grid point | SALib `morris` |
| 4 | Fatigue limit state g = ln A - m ln S - ln N_d, m = 3, A = 1e12, S = 50 MPa, N_d = 1e6, COV 0.1 on S and A | S1 (stress, sn) | S_stress = m^2 s_S^2 / (m^2 s_S^2 + s_A^2), s^2 = ln(1 + COV^2) | digitalmodel `sensitivity_analysis` (Jansen, Monte Carlo); SALib `sobol` (normal inputs) |

Table 1. Matched cases and their references.

Case 4 is the only sensitivity code in `src/digitalmodel` that computes the same quantity as SALib. A search of `src/` for Sobol, Morris, Saltelli and Jansen finds no other variance-based estimator. Every other sensitivity routine is one-at-a-time.

## 2. Results

SALib 1.5.1, Python 3.12, numpy 1.26.4, seed 1. Sobol uses N = 8,192 base samples (N = 4,096 for case 4) without second-order terms. Morris uses 500 trajectories.

| Case | Quantity | Tool | Reference | Estimate | Max abs. error | Evaluations |
|---|---|---|---|---|---:|---:|
| Ishigami | S1 | SALib sobol | 0.3139, 0.4424, 0.0000 | 0.3141, 0.4437, -0.0002 | 0.0013 | 40,960 |
| Ishigami | ST | SALib sobol | 0.5576, 0.4424, 0.2437 | 0.5574, 0.4424, 0.2437 | 0.0002 | 40,960 |
| g-function | S1 (x1-x4) | SALib sobol | 0.7162, 0.1790, 0.0237, 0.0072 | 0.7162, 0.1790, 0.0236, 0.0071 | 0.0001 | 81,920 |
| g-function | ST (x1-x4) | SALib sobol | 0.7871, 0.2422, 0.0343, 0.0105 | 0.7871, 0.2421, 0.0343, 0.0105 | 0.0001 | 81,920 |
| Ishigami | Morris mu* | SALib morris | 7.704, 7.875, 6.249 | 7.929, 7.875, 6.849 | 0.600 | 2,000 |
| g-function | Morris mu* (x1-x4) | SALib morris | 2.592, 1.481, 0.592, 0.334 | 2.612, 1.507, 0.590, 0.337 | 0.026 | 4,500 |
| Fatigue | S1 | digitalmodel Jansen | 0.9000, 0.1000 | 0.9028, 0.1414 | 0.0414 | 20,000 |
| Fatigue | S1 | SALib sobol | 0.9000, 0.1000 | 0.9000, 0.1001 | 0.0001 | 16,384 |
| Fatigue | ST | SALib sobol | 0.9000, 0.1000 | 0.9000, 0.1000 | 0.0000 | 16,384 |

Table 2. Matched results. The g-function inputs x5-x8 (a = 99) have S1 = 0.0001 and ST = 0.0001; SALib returns 0.0001-0.0002. Reproduce with `python scripts/oss_pilots/salib_matched_cases.py`.

SALib 1.6.0 (numpy 2.5.5, outside the digitalmodel environment) returns the same Sobol errors (0.0013 and 0.0002 on Ishigami, 0.0001 on the g-function) and the same fatigue indices. Its Morris sampler draws different trajectories for the same seed. At 500 trajectories its Ishigami mu* is 7.554, 7.875, 5.899, a 5.6 % error on mu*_3, so Morris tolerances shall be set by trajectory count, not by version.

## 3. Where the codes differ, and which is right

**Fatigue S_sn: digitalmodel 0.1414 against 0.1000.** The closed form governs. With m = 3 and COV 0.1 on both inputs, s_S^2 = s_A^2 = ln 1.01 = 0.009950. So S_stress = 9 x 0.009950 / (10 x 0.009950) = 0.9 and S_sn = 0.1, and ST = S1 because the limit state is additive. The in-house estimator is unbiased. Over 20 seeds its mean S_sn is 0.0987 at n = 5,000 (std 0.0165) and 0.1003 at n = 500,000 (std 0.0013), so the seed-1 value is a 2.5-sigma draw, not a defect. SALib's scrambled Sobol' sequence gives std 0.0002 at 16,384 evaluations (20 seeds). That is about 80 times smaller than the in-house std at a similar 20,000 evaluations. This sampling efficiency is the lesson worth taking from SALib.

**Ishigami Morris mu*_1 and mu*_3: SALib 7.929 and 6.849 against 7.704 and 6.249 at 500 trajectories.** The exact grid enumeration governs; the gap is sampling noise. Over 5 seeds SALib gives mu*_3 = 6.489 (std 0.297) at 500 trajectories, 6.300 (std 0.089) at 5,000 and 6.292 (std 0.018) at 20,000. mu*_1 converges in the same way: 7.719 (std 0.006) at 20,000 against 7.704. A residual of 0.2-0.7 % remains at 20,000 trajectories. It is not established whether this residual comes from correlation inside SALib's trajectory design or from the 5-seed sample, because a larger seed study was not run. A hand check fixes mu*_2: the grid values of sin^2 x2 are 0, 3/4, 3/4, 0, so every grid step changes 7 sin^2 x2 by 5.25, and mu*_2 = 5.25 / (2/3) = 7.875. SALib returns 7.875 exactly.

**g-function mu*_1.** By hand, abs(4x - 2) changes by 4/3 on both grid pairs and its grid mean is 4/3. So mu*_1 = (4/3)/(2/3) x (7/6) x (5.833/5.5) x (10.333/10) x (100.333/100)^4 = 2.5915. SALib returns 2.612 at 500 trajectories (0.8 %).

**Morris ranking on Ishigami.** On the p = 4 grid, mu*_2 = 7.875 > mu*_1 = 7.704, while ST_1 = 0.5576 > ST_2 = 0.4424. Morris therefore ranks x2 first and the total index ranks x1 first. This is a property of the method on a coarse grid, not a SALib error. On the g-function, Morris ranks x1-x4 in the same order as ST. A Morris screen of CFD set-up inputs should be read as "which inputs can be dropped". It should not be read as a variance ranking among inputs whose mu* values lie within a few percent of each other.

## 4. Recommendation

| Option | Verdict | Reason |
|---|---|---|
| Adopt as an optional adapter | **Yes**, SALib 1.5.1 pinned | Reproduces every closed form in Table 2. MIT licence. Morris and Sobol samplers with confidence intervals and total indices, which the in-house code lacks |
| Learn from it | **Yes** | Quasi-random (Sobol' sequence) sampling: about 80 times smaller estimator std at equal cost on case 4. Total-effect indices and bootstrap confidence intervals should be considered for `fatigue_reliability.sensitivity_analysis` in a separate reviewed change |
| Replace in-house code | No | The in-house Jansen estimator converges to the closed form. Replacing it would move published Monte Carlo numbers for no accuracy gain at the default sample size |
| Skip | No | No other variance-based screening exists in `src/` |

Table 3. Recommendation.

Constraints on adoption:

- SALib shall stay out of the required dependencies. Tests that use it skip when it is absent.
- SALib 1.6.0 should wait for the repository's numpy 2 migration (the same blocker recorded for metocean-stats 1.3.0 in `pyproject.toml`). Until then, install 1.5.1.
- With SALib 1.5.1 and pandas 2.2, `SALib.util` emits a `FutureWarning` from `pd.unique` on a list, and the repository's pytest configuration turns that warning into an error. The two SALib test modules filter that one warning by its message.
- Screening on 2-D or coarse CFD cases ranks inputs only. The top inputs shall be confirmed on the grid triplet before a result depends on them (`docs/oss-landscape/openfoam-frontier.md`, Table 5).

## 5. What is left

- Running the existing Morris pilot (`salib_morris_screen.py`) on the 2-D OpenFOAM sloshing case inputs through the runner. This needs the runner and its run time, and was not part of this desk pilot.
- Adding total indices and confidence intervals to the in-house estimator: separate issue, if the owner wants it.
- Moving to SALib 1.6.0 after the numpy 2 migration.
