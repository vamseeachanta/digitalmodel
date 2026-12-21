# Numerical and validation uncertainty of CFD results

**Answer.** `digitalmodel.verification_uncertainty` gives the numerical uncertainty of a result from four or more grids, also when the grids converge unevenly, and states whether the result is validated at level U_V. Use the three-grid index in `digitalmodel.verification` for three grids. Issue [#4835](https://github.com/vamseeachanta/digitalmodel/issues/4835).

```python
from digitalmodel.verification_uncertainty import (
    combined_numerical_uncertainty, least_squares_uncertainty,
    repeat_run_uncertainty, settled_window_uncertainty, validation_statement,
)

grid = least_squares_uncertainty(h, values)          # four or more grids
iteration = settled_window_uncertainty(history, samples_per_period=400)
repeats = repeat_run_uncertainty([run_1, run_2, run_3])
u_num = combined_numerical_uncertainty(
    grid=grid.uncertainty, iterative=iteration.uncertainty,
    other=repeats.uncertainty_of_one_run)
print(validation_statement(result, data, u_data=..., u_input=..., u_numerical=u_num).text)
```

All uncertainties are expanded ones at about 95 % coverage, in the unit of the result.

## 1. Sources

| Short name | Document | Parts used | SHA-256 of the file read |
|---|---|---|---|
| ITTC | [ITTC 7.5-03-01-01](https://www.ittc.info/media/11950/75-03-01-01.pdf), Uncertainty Analysis in CFD, Verification and Validation Methodology and Procedures, Revision 05, 2024 | Sections 3.2, 3.4, 4.1 and 4.2; Eqs. (9) to (24); Tables 1, 3, 4, 5 | `b8b2c8aaaf6a0443df334760eeb3d65cea8fde80c886e4436fea630686bfe7a0` |
| ITTC register | [ITTC 0.0 Register](https://www.ittc.info/media/11718/0_0.pdf), Revision 10, 2024: lists Revision 05 as the current one | Entry 7.5-03-01-01 | `cf11941f557d492d50e61e018f0ea8eac25cbf8d140b358ecb084fa3a23caf69` |
| EH | [L. Eça and M. Hoekstra, J. Comput. Phys. 262 (2014) 104-130](https://www.marin.nl/en/publications/a-procedure-for-the-estimation-of-the-numerical-uncertainty-of-cfd-calculations-based-on-grid-refinement-studies), copy on the publications page of MARIN, the second author's institute | Sections 2.3, 2.4, 3; Appendices A and B | `089dd9bb522b85a833dba4b778b9da9d37aee3a66cacad0535958a4f31827b92` |
| ITTC-EX | [ITTC 7.5-03-02-01](https://www.ittc.info/media/11954/75-03-02-01.pdf), Uncertainty Analysis in CFD, Examples for Resistance and Flow, Revision 02, 2024 | Section 2.3; Tables 3, 4, 6, 7 | `dbfa1308bdff93de20b8810f3941cc316926c712b83a4ff4a108734bbb14dd60` |
| GUM | [JCGM 100:2008](https://www.bipm.org/documents/20126/2071204/JCGM_100_2008_E.pdf), Guide to the expression of uncertainty in measurement | 4.2.1 to 4.2.3, 4.2.6, 4.4.3, G.3.3, Tables 1 and G.2 | `41bbf068fbc0d7986c98691b2d1af6680cb3044f6a1a89b3560933ed9ef9626c` |
| NIST | [NISTIR 8298](https://nvlpubs.nist.gov/nistpubs/ir/2020/NIST.IR.8298.pdf), Summary of Industrial Verification, Validation, and Uncertainty Quantification Procedures in CFD, 2020 | Eqs. (10), (14), (19) | `824f64c92c7764b74a2e0797591dd44728a97a6742dea5a0ae4fdbade6df68ec` |

Table 1. Sources, all opened on 19 December 2026. The documents are not stored in this repository.

## 2. Discretisation uncertainty from four or more grids

| Step | Rule | Source |
|---|---|---|
| Fit | Value = φ₀ + α hᵖ by least squares, once without weights and once with weights proportional to 1/h | EH Eqs. (8), (12), (16) |
| 0.5 ≤ p ≤ 2 | Use this fit. If both fits qualify, take the one with the smaller standard deviation σ | EH Appendix A |
| p > 2 | Best of the fits in h and in h² | EH Appendix A |
| p < 0.5, negative or not established | Best of the fits in h, h² and h + h² | EH Appendix A |
| Data range | Δ = (largest − smallest value) / (number of grids − 1) | EH Eq. (19) |
| Safety factor | 1.25 when 0.5 ≤ p < 2.1 and σ < Δ; otherwise 3 | EH Section 3 |
| σ < Δ | U = safety factor × error + σ + distance of the value from the fit | EH Eq. (20) |
| σ ≥ Δ | U = 3 (σ/Δ) × (error + σ + distance of the value from the fit) | EH Eq. (21) |

Table 2. Rules as built.

Three choices are this module's own, because the sources leave them open:

- **Oscillation.** EH treats oscillatory data as an anomalous case but gives no test for it. Here a family is oscillatory when every change between neighbouring grids has the opposite sign of the one before. The result is a bound with a safety factor of 3 and no order.
- **Search range.** The observed order is searched from −10 to 10. A best fit on the edge counts as "not established".
- **Equal values.** A family with the same value on every grid is refused, because Δ is zero.

## 3. Worked examples

The ITTC inputs are printed to four decimals. That rounding alone moves the fitted p of the JBC family by up to about 0.08.

| Case (values × 10³) | Item | Published | Weighted fit, σ without the grid count | Rules of Table 2 |
|---|---|---:|---:|---:|
| JBC friction, 5 grids | p | 1.717 | 1.750 | 1.750 |
| | φ₀ | 3.2240 | 3.2237 | 3.2237 |
| | U, finest grid | 0.0118 | 0.0114 | 0.0116 |
| JBC total, 5 grids | p | 0.7216 | 0.7228 | 0.7595 |
| | φ₀ | 4.0748 | 4.0733 | 4.0747 |
| | U, finest grid | 0.0286 | 0.0285 | 0.0271 |
| KCS friction, 6 grids | p | −1.209 | −1.206 | none reported |
| | error estimate | 0.0898 | 0.0898 | 0.0856 |
| | U, finest grid | 0.1186 | 0.1187 | **0.2686** |
| KCS total, 6 grids | p | −0.0835 | −0.0843 | none reported |
| | error estimate | 0.1584 | 0.1585 | 0.1624 |
| | U, finest grid | 0.2067 | 0.2068 | **0.5006** |

Table 3. ITTC Tables 3 and 5 against this module.

**The published tables do not follow the published rules in two places.**

- **Safety factor.** ITTC Table 5 uses 1.25 for the KCS family, where p is below 0.5. ITTC Section 3.2 and EH both give 3 there. The KCS uncertainty by the rules is therefore 9.6 % of the friction coefficient, not 4.23 %, and 16.3 % of the total, not 6.75 %.
- **Standard deviation.** The printed σ matches the weighted fit only when the number of grids is left out of the sum. EH Appendix B includes it. Leaving it out also makes the weighted fit win the selection every time.

The module follows the rules. The tests check both columns: the printed numbers with ITTC's arithmetic, and the rules.

EH shows its own examples as plots only, without grid values, so none can be reproduced.

| Example | Published | Computed |
|---|---|---|
| ITTC-EX Table 3, U_V from U_D 2.5 % and U_SN 1.7 % | 3.1 %, not validated (E = 7.2 %) | 3.0 %, not validated |
| ITTC-EX Table 3, U_V from 2.5 % and 0.4 % | 2.6 %, not validated (E = 8.5 %) | 2.5 %, not validated |
| ITTC-EX Table 4, U_V from 2.5 % and 3.7 % | 4.4 %, not validated (E = 5.9 %) | 4.5 %, not validated |
| ITTC-EX Table 4, U_V from 2.5 % and 1.5 % | 3.0 %, not validated (E = 8.1 %) | 2.9 %, not validated |
| ITTC-EX Table 6, U_V from 3.7 % and 2.6 %; 3.7 % and 1.0 % | 4.5 %; 3.8 %, neither validated | 4.5 %; 3.8 %, neither validated |
| ITTC-EX Table 7, U_V from 3.7 % and 3.6 %; 3.7 % and 1.4 % | 5.1 %; 3.9 %, neither validated | 5.2 %; 4.0 %, neither validated |
| GUM 4.4.3, 20 repeats: s and s/√20 | 1.489 and 0.333 °C | 1.489 and 0.333 °C |

Table 4. Validation and repeat examples. The 0.1 % differences come from the one-decimal inputs.

## 4. Iteration, repeats and the validation statement

- **Iteration.** Half the range over the last two periods of oscillation (ITTC-EX Section 2.3.1). The caller gives the period. The source sets no limit for "settled", so the drift between the two periods is reported without a verdict. ITTC-EX shows its example as a plot, so it is not reproduced.
- **Repeats.** Standard deviation of independent repeats times the 95 % Student factor, for one run or for the mean (GUM).
- **Combination.** Root sum of squares (ITTC Eq. (22)), or the plain sum that NIST Eq. (14) recommends because the parts may not be independent.
- **Validation.** E = result − data and U_V² = U_data² + U_input² + U_numerical². ITTC Eq. (23) has the data and numerical terms; the input term is from NIST Eq. (10). The text reads "validated at level U_V" only when |E| < U_V. A large U_V makes that easy to reach, so quote U_V with the verdict.

## 5. One committed record with five grids

[`sloshing-convergence.json`](../../api/cfd/sloshing-convergence.json) holds the free-decay sloshing frequency on five grids at one time step (tank breadth 1.0 m, fill 0.3 m). A search of the committed CFD records found no other with four or more grids for one quantity.

| Item | Value |
|---|---:|
| Frequency on the finest grid (160 cells over the breadth) | 0.755807 Hz |
| Observed order | 0.16, so the fall-back models apply |
| Error model chosen | h + h², without weights |
| Safety factor | 3 |
| Grid uncertainty | 0.00040 Hz (0.053 %) |
| Three-grid index already in the record | 0.124 % |
| Distance from linear theory, 0.758054 Hz | −0.00225 Hz (−0.30 %), 5.6 times the grid uncertainty |

Table 5. The method applied to the record.

Grid error does not explain the 0.30 % gap. This agrees with the record's own verdict, which puts the gap down to finite wave amplitude. There is no validation statement: the record gives no iterative, input or reference uncertainty. No benchmark status changes.

## 6. Left out

- **Factor-of-safety method of Xing and Stern (2010)**, ITTC Section 3.1, and the correction-factor method in ITTC-EX: three-grid methods, outside the issue.
- **ASME V&V 20**: not free, not opened. The input term is taken from the NIST summary of it.
- **How to estimate U_input and U_data**: the caller supplies them. NIST Eq. (19) gives the sensitivity method for U_input.
- **Programme requirement U_reqd**, ITTC Eq. (24): no requirement is set in the registry to compare with.
