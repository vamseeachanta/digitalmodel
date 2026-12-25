# SALib matched cases (#5770, pilot P15)

**Decision.** Adopt SALib as an optional adapter for Sobol and Morris screening, pinned to SALib 1.5.1 until the numpy 2 migration. Keep the in-house `fatigue_reliability.sensitivity_analysis` as it is, and learn from SALib's quasi-random sampling and total indices. At equal cost on the fatigue case, SALib's S_sn spread is 74 times (16,384 evaluations) and 42 times (20,000 evaluations) smaller than the in-house spread over seeds 0-19 (Section 3). On every matched case SALib reproduces the closed-form or exact-grid value: Sobol S1 and ST to 0.0013 or better, and Morris mu* to 5 % at 5,000 trajectories. SALib 1.6.0 requires numpy >= 2. It cannot be installed beside digitalmodel's `numpy>=1.24,<2` pin without replacing numpy: the overlay installs numpy 2.5.5 and `pyarrow` then fails on import (`_ARRAY_API not found`).

Scope: `scripts/oss_pilots/salib_matched_cases.py` holds the cases and `tests/scripts/test_salib_matched_cases.py` pins them. The test module is skipped when SALib is absent. No engineering number in the repository changes.

## 1. Matched cases

Each case is checked against a reference that needs neither SALib nor sampling. Only case 4 runs both SALib and digitalmodel on the same input. Cases 1-3 compare SALib with an analytic or enumerated reference, because digitalmodel has no general Sobol or Morris routine.

| # | Case | Quantity | Reference | Comparator |
|---|---|---|---|---|
| 1 | Ishigami, a = 7, b = 0.1, x_i ~ U(-pi, pi) | S1, ST | Closed form (Ishigami and Homma 1990; Saltelli et al. 2008, *Global Sensitivity Analysis: The Primer*, sec. 4.10, exercise 5, eq. (4.34), pp. 179-182; a = 7, b = 0.1 from sec. 5.3.4, exercise 2) | SALib `sobol` |
| 2 | Sobol g-function, a = (0, 1, 4.5, 9, 99, 99, 99, 99), x_i ~ U(0, 1) | S1, ST | V_i = 1/(3(1+a_i)^2), V = prod(1+V_i) - 1 (Sobol' 1993; Saltelli et al. 2010, Comput. Phys. Commun. 181) | SALib `sobol` |
| 3 | Cases 1 and 2 | Morris mu*, p = 4, Delta = 2/3 | Exact mean of abs(EE) over every Morris grid pair and grid point | SALib `morris` |
| 4 | Fatigue limit state g = ln A - m ln S - ln N_d, m = 3, A = 1e12, S = 50 MPa, N_d = 1e6, COV 0.1 on S and A | S1 (stress, sn) | S_stress = m^2 s_S^2 / (m^2 s_S^2 + s_A^2), s^2 = ln(1 + COV^2) | digitalmodel `sensitivity_analysis` (Jansen variant, Monte Carlo); SALib `sobol` (normal inputs) |

Table 1. Matched cases and their references.

Case 4 is the only sensitivity code in `src/digitalmodel` that computes the same quantity as SALib. A search of `src/` for Sobol, Morris, Saltelli and Jansen finds no other variance-based estimator. The other sensitivity routines are one-at-a-time, correlation or regression based. The OrcaFlex results-analysis Monte Carlo routine (`perform_monte_carlo_sensitivity`) reports Pearson and Spearman correlations and leaves `sobol_index` unevaluated.

## 2. Results

SALib 1.5.1, Python 3.12, numpy 1.26.4, seed 1. Sobol uses N = 8,192 base samples (N = 4,096 for case 4) without second-order terms. Morris uses 500 trajectories.

| Case | Quantity | Tool | Reference | Estimate | Max abs. error | Evaluations |
|---|---|---|---|---|---:|---:|
| Ishigami | S1 | SALib sobol | 0.3139, 0.4424, 0.0000 | 0.3141, 0.4437, -0.0002 | 0.0013 | 40,960 |
| Ishigami | ST | SALib sobol | 0.5576, 0.4424, 0.2437 | 0.5574, 0.4424, 0.2437 | 0.0002 | 40,960 |
| g-function | S1 (x1-x4) | SALib sobol | 0.7162, 0.1790, 0.0237, 0.0072 | 0.7162, 0.1790, 0.0236, 0.0071 | 0.0001 | 81,920 |
| g-function | ST (x1-x4) | SALib sobol | 0.7871, 0.2422, 0.0343, 0.0105 | 0.7871, 0.2421, 0.0343, 0.0105 | 0.0001 | 81,920 |
| Ishigami | Morris mu* | SALib morris | 7.704, 7.875, 6.249 | 7.929, 7.875, 6.849 | 0.600 | 2,000 |
| g-function | Morris mu* (x1-x4) | SALib morris | 2.592, 1.481, 0.592, 0.334 | 2.612, 1.506, 0.590, 0.337 | 0.026 | 4,500 |
| Fatigue | S1 | digitalmodel Jansen variant | 0.9000, 0.1000 | 0.9028, 0.1414 | 0.0414 | 20,000 |
| Fatigue | S1 | SALib sobol | 0.9000, 0.1000 | 0.9000, 0.1001 | 0.0001 | 16,384 |
| Fatigue | ST | SALib sobol | 0.9000, 0.1000 | 0.9000, 0.1000 | 0.0000 | 16,384 |

Table 2. Matched results. The g-function inputs x5-x8 (a = 99) have S1 = 0.0001 and ST = 0.0001; SALib returns 0.0001-0.0002. Reproduce with `python scripts/oss_pilots/salib_matched_cases.py`.

SALib 1.6.0 (numpy 2.5.5, outside the digitalmodel environment) returns the same Sobol errors (0.0013 and 0.0002 on Ishigami, 0.0001 on the g-function) and the same fatigue indices. Its Morris sampler draws different trajectories for the same seed. At 500 trajectories its Ishigami mu* is 7.554, 7.875, 5.899, a 5.6 % error on mu*_3, so Morris tolerances shall be set by trajectory count, not by version.

## 3. Where the codes differ, and which is right

**Fatigue S_sn: digitalmodel 0.1414 against 0.1000.** The closed form governs. With m = 3 and COV 0.1 on both inputs, s_S^2 = s_A^2 = ln 1.01 = 0.009950. So S_stress = 9 x 0.009950 / (10 x 0.009950) = 0.9 and S_sn = 0.1, and ST = S1 because the limit state is additive.

The in-house estimator is a Jansen variant, not the Jansen estimator of Saltelli et al. (2010), Table 2(c), which uses mean squared differences. Its numerator is a centred variance of f_B - f_AB_i, its denominator is the pooled variance of the 2n outputs, and negative results are clipped to zero. It is therefore biased at finite n. For this Gaussian limit state with q = S_stress = 0.9, the mean before clipping is E[S_sn] = 1 - 2(n - 1)[q^2/(2n - 1) + q(1 - q)/(2n - 3)]: 0.28 at n = 2, 0.177143 at n = 5 and 0.1000720 at n = 5,000. Clipping can only raise the mean. A 400,000-replicate replay gives 0.17721 (standard error 0.00071) unclipped and 0.289 clipped at n = 5. At the default n = 5,000 the bias, 0.000072, is small against the spread, and the estimator converges in this example. Over seeds 0-19 its mean S_sn is 0.098702 (SD 0.016524) at n = 5,000, 0.100141 (SD 0.005430) at n = 50,000 and 0.100342 (SD 0.001318) at n = 500,000. The seed-1 value of 0.141437 lies 2.51 SD above 0.1. `scripts/oss_pilots/salib_matched_cases.py` holds the expectation as `jansen_variant_mean_sn`, and `tests/scripts/test_salib_matched_cases_bias.py` pins it.

| Base samples n per method | Evaluations each | SD of S_sn, digitalmodel / SALib | RMSE against 0.1, digitalmodel / SALib | SD ratio | RMSE ratio |
|---:|---:|---:|---:|---:|---:|
| 4,096 | 16,384 | 0.01320980 / 0.00017861 | 0.01388699 / 0.00018032 | 73.96 | 77.01 |
| 5,000 | 20,000 | 0.01652354 / 0.00038907 | 0.01657445 / 0.00039061 | 42.47 | 42.43 |

Table 3. Fatigue S_sn over seeds 0-19 at equal cost, SALib 1.5.1, numpy 1.26.4. SD is the population SD (ddof = 0). 5,000 is the in-house default; 4,096 is a power of two, the sample size at which a Sobol' sequence keeps its balance properties (SALib warns otherwise). The ratios use the unrounded SDs.

An earlier draft quoted a ratio of about 80. That figure divided rounded SDs (0.0165/0.0002 = 82.5) and mixed budgets: the in-house SD at 20,000 evaluations against the SALib SD at 16,384 gives 0.01652354/0.00017861 = 92.5. At equal cost SALib is 42-77 times more accurate in RMSE on this case. The comparison changes both the sampling (pseudo-random against scrambled Sobol') and the first-order formula, so it does not isolate the benefit of the sampling. Which of the two accounts for the gain is not established; a run of the in-house formula on Sobol' points was not made.

**Ishigami Morris mu*_1 and mu*_3: SALib 7.929 and 6.849 against 7.704 and 6.249 at 500 trajectories.** The exact grid enumeration governs; the gap is sampling noise. Over seeds 1-5 (SALib 1.5.1 skips reseeding for seed 0, so seed 0 is not reproducible) SALib gives mu*_3 means of 6.319 (population SD 0.397) at 500 trajectories, 6.297 (0.092) at 5,000 and 6.272 (0.057) at 20,000. mu*_1 gives 7.784, 7.654 and 7.734. At 20,000 trajectories the residuals against the grid values are 0.37 % on mu*_3 and 0.39 % on mu*_1. The mu*_3 residual, 0.023, is below the standard error of a 5-seed mean (about 0.028); the mu*_1 residual, 0.030, is about two standard errors (0.015). Whether a residual remains in SALib's trajectory design is therefore not established; a larger seed study was not run. A hand check fixes mu*_2: the grid values of sin^2 x2 are 0, 3/4, 3/4, 0, so every grid step changes 7 sin^2 x2 by 5.25, and mu*_2 = 5.25 / (2/3) = 7.875. SALib returns 7.875 exactly.

**g-function mu*_1.** By hand, abs(4x - 2) changes by 4/3 on both grid pairs and its grid mean is 4/3. So mu*_1 = 2/(1 + a_1) x prod over j > 1 of (a_j + 4/3)/(1 + a_j) = 2 x (7/6) x (35/33) x (31/30) x (301/300)^4 = 2.591506. The earlier draft used 5.833, 10.333 and 100.333 in the numerators, giving 2.591240. SALib returns 2.612 at 500 trajectories (0.8 %).

**Morris ranking on Ishigami.** On the p = 4 grid, mu*_2 = 7.875 > mu*_1 = 7.704, while ST_1 = 0.5576 > ST_2 = 0.4424. Morris therefore ranks x2 first and the total index ranks x1 first. This is a property of the method on a coarse grid, not a SALib error. On the g-function, Morris ranks x1-x4 in the same order as ST. A Morris screen of CFD set-up inputs should be read as "which inputs can be dropped". It should not be read as a variance ranking among inputs whose mu* values lie within a few percent of each other.

## 4. Recommendation

| Option | Verdict | Reason |
|---|---|---|
| Adopt as an optional adapter | **Yes**, SALib 1.5.1 pinned | Reproduces every closed form in Table 2. MIT licence. Morris and Sobol samplers with confidence intervals and total indices, which the in-house code lacks |
| Learn from it | **Yes** | On case 4 at equal cost, SALib's S_sn SD is 74 times smaller at 16,384 evaluations and 42 times smaller at 20,000 (Table 3). Sampling and formula both differ, so the share due to Sobol' sampling is not established. Total-effect indices and bootstrap confidence intervals should be considered for `fatigue_reliability.sensitivity_analysis` in a separate reviewed change |
| Replace in-house code | No | SALib stays out of the required dependencies (constraint below), so it cannot back a `src/` routine. The in-house Jansen variant converges to the closed form in this example, but at the default n = 5,000 it is 42 times less accurate in RMSE than SALib at equal cost (Table 3). Any change to its sampling or formula moves published Monte Carlo numbers; a separate reviewed change is recommended |
| Skip | No | No other variance-based screening exists in `src/` |

Table 4. Recommendation.

Constraints on adoption:

- SALib shall stay out of the required dependencies. Tests that use it skip when it is absent.
- SALib 1.6.0 should wait for the repository's numpy 2 migration (the same blocker recorded for metocean-stats 1.3.0 in `pyproject.toml`). Until then, install 1.5.1.
- With SALib 1.5.1 and pandas 2.2, `SALib.util` emits a `FutureWarning` from `pd.unique` on a list, and the repository's pytest configuration turns that warning into an error. The two SALib test modules filter that one warning by its message.
- Screening on 2-D or coarse CFD cases ranks inputs only. The top inputs shall be confirmed on the grid triplet before a result depends on them (`docs/oss-landscape/openfoam-frontier.md`, Table 5).

## 5. What is left

- Running the existing Morris pilot (`salib_morris_screen.py`) on the 2-D OpenFOAM sloshing case inputs through the runner. This needs the runner and its run time, and was not part of this desk pilot.
- Adding total indices and confidence intervals to the in-house estimator, and testing whether Sobol' sampling alone closes the accuracy gap in Table 3: separate issue, if the owner wants it.
- Moving to SALib 1.6.0 after the numpy 2 migration.
