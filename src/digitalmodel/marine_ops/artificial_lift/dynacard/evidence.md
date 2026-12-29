# Dynacard evidence table

Answer: the downhole-card transform and the pump-fillage and fluid-load calculations agree with a second analysis program on four or five retained field captures. The RP 11L design correlations reproduce three published worked examples. No data establishes classifier accuracy on field wells; every diagnostic label is a hypothesis.

Each row names a claim the module makes, the data that tests it, what that test proves and what is still missing.
The data classes are kept apart:

- **Synthetic**: cards from `card_generators.py` or analytic boundary conditions. They test arithmetic and internal consistency only.
- **Normalized**: the CC0 diagnostic plate ([Mendeley Data 10.17632/hnfwm9mjs6.1](https://doi.org/10.17632/hnfwm9mjs6.1)) and the digitized archive shapes in `data/example_cards.json`. These are 0-1 shapes without engineering units, one canonical exemplar per class on the plate, and they are not field measurements.
- **Published example**: dimensional worked examples printed in a publication. They are not field measurements.
- **Field capture**: the five anonymized well files in `tests/marine_ops/artificial_lift/test_data/cleansed_well_00[1-5].json`, also present as `dynacard/testdata/field_well_*.json`. Each holds a measured surface card. It also holds the downhole card, fillage and fluid load computed by the program that originally analysed the well. Those stored results are another program's calculation, not a downhole measurement. The captures carry no independently confirmed diagnosis.

| Claim | Data class | Data and test | What it proves | What is missing |
|---|---|---|---|---|
| **Classification**: a card is assigned one of 18 eligible failure modes (20 defined) | Synthetic | Generator cards, 5-fold CV in `training.py`; shipped 19-feature model metadata `cv_accuracy` 0.9942; shape-only model 96.185 % (`plate-classifier-score.md`); round trip through the default solver: 15 of 20 labels retained, 18 of 20 with the diagnostic card (README) | The classifier separates its own generator's classes; the solver round trip preserves most generator labels at one geometry | Independence from the generator. CV and round-trip counts are self-consistency, not accuracy |
| Classification | Normalized | CC0 plate, 10 load curves: shape-only model 5 of 8 literal labels and 6 of 10 including two ASSUMED crosswalks; shipped model 0 to 5 of 10 across four ASSUMED scales (`plate-classifier-score.md`, `testdata/plate_classifier_score.json`) | Partial agreement with one published exemplar per class after assumed scaling | Independence: the generators were tuned to these plate shapes. One exemplar per class gives no class rate. Tagging up, tagging down, plunger out of barrel and sand are all predicted as travelling-valve leak |
| Classification | Normalized | 245 digitized archive shapes (`field-archive-digitized`, 4 folder labels) | Nothing about accuracy; they are not scored by any test | Label provenance and licence are not recorded in the repository. No crosswalk to the 18 modes. No units |
| Classification | Field capture | None scored. The five captures have no confirmed labels. The only recorded field result (#1864, issue #1855 card, older solvers) gave `ROD_PARTING` at 100 % confidence on a producing well | Nothing about accuracy | A labelled, dimensioned field corpus with reuse rights (#1872 not received; the #1874 GitHub set is quarantined pending provenance). Field accuracy is NOT_EVALUATED |
| **Load calculation**: surface card to downhole card (Everitt-Jennings default) | Synthetic | Analytic static and harmonic boundary cases, 0.2 % position and 1 % load tolerance (`test_solver_analytical.py`); exact-inverse round trip | The discretisation solves the stated wave equation | Nothing beyond the model's own equations |
| Load calculation, Everitt-Jennings | Field capture | 5 measured surface cards against the stored downhole cards: median load nRMSE 0.94 %, maximum 2.15 %; minimum-load error up to 27.7 % on one card and peak-load error up to 4.6 % (`test_solver_parity.py`, `testdata/solver_guard_results.json`) | Cross-program agreement with another wave-equation solution on real inputs | A measured downhole load (pump dynamometer or gauge). Damping calibration. Deviated-well friction. Wells outside these five |
| Load calculation, Gibbs (comparison only) and legacy finite difference | Synthetic and field capture | Gibbs: closed-form cases plus the same 5 cards, median 1.3 %, maximum 2.0 % (README). Legacy finite difference: synthetic static, harmonic and cycle-closure checks in `test_dynacard_regressions.py` | Gibbs: same scope as the row above. Finite difference reproduces the synthetic compression verdict with and without a closing sample | Finite difference is unqualified and should not be used for reported values |
| Load calculation: RP 11L design quantities (PPRL, MPRL, peak torque, PRHP, Sp, PD) | Published example | API RP 11L (1988) form example, Gipson and Swaim (1980), Takacs (2003) chapter 3 (`test_rp11l_validation_cases.py`, `validation_cases/*.yaml`) at printed precision and chart-reading tolerances | The correlation arithmetic reproduces the printed worked examples, including one recorded conflict in a published speed ratio | Comparison of RP 11L predictions with measured polished-rod loads |
| Load calculation: fluid load from the downhole card | Field capture | 4 captures against the stored program's fluid load: errors +1.79, +2.21, +0.43, +1.47 % end to end; criterion mean absolute error below 6 % (`test_solver_parity.py`) | Agreement of the corner-based fluid-load definition with the other program | A measured fluid load or intake pressure |
| **Pump fillage**: net/gross plunger travel from the downhole card corners | Synthetic | Constructed cards with a known end of load transfer: 60, 50, 70 and 100 % at every origin and direction; monotonic fluid-pound sweep (`test_corners.py`) | The corner rule returns the constructed fill on clean shapes | Noise, gas compression curvature and unusual shapes |
| Pump fillage | Field capture | 4 captures against stored program fillage (88.37 to 97.92 %): end to end within 0.85 percentage point; on the stored downhole card, isolating the fillage rule from the solver, within 0.83 percentage point (`test_solver_parity.py`, `test_fillage_reference_card.py`) | The fillage definition matches the other program's on these cards | Cards below 88 % fillage (no usable severe fluid-pound capture). Fillage against measured production or well tests. Gas-interference cards |
| Pump fillage | Normalized | 45 `INCOMPLETE_FILLAGE` and 45 `FILLAGE_COLLAPSE` archive shapes | Nothing; they carry no numerical fillage value | Fillage values for those shapes |

Table 1. Module claims, the data that test them, what each test proves and what is missing.

Other calculators (gearbox torque, power, rod buckling, lift capacity, CPIP, production) are outside this table, which makes no claim about them.

## Data added in this revision

No data was added in this revision.
None of the candidate open sets met all three conditions: a licence stated at the source, a size under 2 MB, and a download that needs no workaround.
The two GitHub solver-fixture repositories listed in #1874 state no licence.
The CC BY 4.0 labelled set listed there is quarantined pending provenance.
The Nascimento set (#1872) is available only on request.

## Operator reporting

Report the downhole card, fillage and geometric metrics.
Do not quote classifier confidence as a field probability.
