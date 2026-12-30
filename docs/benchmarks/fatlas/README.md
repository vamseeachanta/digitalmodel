# FATLAS benchmark: C203 S-N classes and chain T-N curves against test data

Issues: [#4920](https://github.com/vamseeachanta/digitalmodel/issues/4920), [#4922](https://github.com/vamseeachanta/digitalmodel/issues/4922).
Code: `src/digitalmodel/fatigue/fatlas_benchmark.py`. Tests: `tests/fatigue/test_fatlas_benchmark.py`.
Statistics: `fatlas_benchmark.json` (derived values only).

## Summary

- **As-welded steel.** For all 9 groups, the test mean lies above the DNV-RP-C203 (2011) Table 2-1 in-air class curve. Over life, that is 1.8 to 5.7 times the curve, at fixed slope m = 3. At the characteristic level (test mean minus 2 SD of log N), the pooled data fall below the class curve in all 8 groups (life factor 0.30 to 0.98). The pooled scatter is SD 0.21 to 0.44 in log N, which is wider than the scatter behind the C203 classes. So the characteristic shortfall reflects mixing different sources and steels, not a shifted mean. The largest shortfall is short longitudinal gussets (L ≤ 50 mm, class E): life factor 0.30 at the characteristic level, from 41 failures in 3 sources.
- **TIG-dressed and HFMI-treated welds** (R ≤ 0.15). The mean life is 9.7 to 31 times the as-welded class curve. At the characteristic level the factor is 0.84 to 1.88 for TIG and 2.25 to 3.77 for HFMI. C203 (2011) section 7 credits life improvement factors of up to 3.5 for TIG dressing and up to 4.0 for hammer peening. These pooled data support the TIG credit at the mean, but not at the characteristic level.
- **Weld classifier.** Since #4922, `classify_weld_detail` takes `attachment_length_mm` and returns E, F, F1 or G for a longitudinal attachment (limits 50, 120 and 300 mm). The test mean life is then 1.8 to 2.6 times the assigned curve in every length band. Before, every gusset was class E, and for L > 300 mm the test mean life was 0.45 times that curve. Without a length the classifier still returns E, now with "low" confidence and a note.
- **Mooring chain (176 tests, 3 source labels).** The studless T-N curve in `mooring_resilience.screening` (a_D = 6.0e10, m = 3) lies below the test mean by a life factor of 3.23. It sits at the characteristic level of the new-chain tests (life factor 1.03), but above the corroded-chain characteristic (life factor 0.41).
- **Worked-example chain curve.** #4922 corrected `structural.fatigue.worked_examples` from A = 1.55e15 to a_D = 6.0e10 (m = 3). The old curve lay above all 176 chain failures and predicted lives about 8,000 times longer than the test mean. Lone et al. (engrXiv 2377, section 4.1) quote a_D = 6 × 10^10 (log 10.778) as the DNVGL-OS-E301 (July 2018) studless design value. The standard itself was not consulted.
- **Corroded chain.** The E301 curve has no corrosion term. `ResilienceFactors.chain_corrosion_grade` (1 to 7) now scales the chain life in `mooring_resilience.screening`. The default, grade 1, is new chain.
- **Crack growth.** FATLAS has no crack growth tests on wrought or welded structural steel, only on additively manufactured (AM) steels. Low-alloy AM steel grows at 0.43 times the BS 7910 simplified upper curve (median series). Precipitation-hardening AM steel exceeds it in some series, by up to 4.5 times. The BS 7910 laws should not be applied to those steels without test data.
- **Multiaxial.** On welded steel, the von Mises range gives a mean life factor of 1.56 for proportional loading, 0.84 at 90° phase and 0.49 for frequency-shifted loading. None of the library criteria has a phase input, so none covers non-proportional loading.

## Source and licence

Test data: Yıldırım, H.C. *FATLAS: Fatigue atlas of metallic structures*,
<https://github.com/halidcan/fatlas>, commit `019a909` (`data/processed/sn.csv`,
SHA-256 pinned in the code). The compiled data are CC BY 4.0 and the code is MIT. Each
test point cites its original publication in FATLAS `sources.csv`. Those references
should be cited together with FATLAS.

| Dataset | Licence | Use here | Citation |
|---|---|---|---|
| HCY-welded | CC BY 4.0 | butt, transverse, T-joint, longitudinal (AW, TIG, HFMI) | H.C. Yildirim, compiled from the literature (per-point sources in FATLAS) |
| Ono2021-gusset | CC BY 4.0 | longitudinal gussets with length L | Ono et al., Int J Fatigue 152 (2021) 106167, doi:10.1016/j.ijfatigue.2021.106167 |
| Seitl2025-S460 | CC BY 4.0 | cruciform, AW | Al Khazali et al., Zenodo (2025), doi:10.5281/zenodo.17054222 |
| HCY-mooring | CC BY 4.0 | mooring chain | H.C. Yildirim, compiled from Lone et al. 2021, Fernández et al. 2014, Gabrielsen et al. |
| Deng2025-welded | CC BY-NC-ND 4.0 | **excluded** (non-commercial, no derivatives) | Deng et al., Sci Data (2025), doi:10.1038/s41597-025-06067-5 |

Table 1. FATLAS datasets and how this benchmark uses them.

No raw FATLAS rows are committed. `python -m digitalmodel.fatigue.fatlas_benchmark`
downloads the pinned file to `~/.cache/digitalmodel/fatlas/`, checks its hash, and
regenerates the JSON and plots. `DIGITALMODEL_NETWORK_TESTS=1 pytest
tests/fatigue/test_fatlas_benchmark.py` recomputes every committed statistic from the
pinned file.

## Method

- Fit: log10 N = log10 a − m log10 S, maximum likelihood, normal scatter in log10 N. Run-outs are kept as right-censored lives.
- Slope: fixed at m = 3 to match the C203 first segment. A free-slope fit is reported as a check.
- Failures above 1e7 cycles (the C203 in-air knee) are dropped. Run-outs are kept at any N.
- Characteristic: mean − 2 SD of log10 N, the C203 section 2.4.1 basis. Scatter is pooled over all sources in a group, with no between-source correction.
- Margin: life factor = 10^(log a_test − log a1_code), where values above 1 mean the test lives are longer than the code curve. The stress range at 2e6 cycles is also given.
- Improved welds: only tests with R ≤ 0.15. The HFMI family includes HFMI, HFIP, HiFIT, UIT and UP. Quasi-static pre-loaded series, and TIG series with deliberate defects or applied after cracking, are excluded.
- No thickness correction: the specimens are 3 to 30 mm thick and C203 corrects only above t_ref = 25 mm.
- Groups with fewer than 10 failures are not reported. AW T-joints are therefore absent.

## Welded steel by detail class

| Group | C203 class | Failures / run-outs | SD log N | S at 2e6, mean (MPa) | S at 2e6, mean − 2 SD (MPa) | S at 2e6, C203 (MPa) | Life factor, mean | Life factor, mean − 2 SD | Free m | Sources |
|---|---|---|---|---|---|---|---|---|---|---|
| `butt_AW` | D | 27 / 3 | 0.41 | 161 | 86 | 90 | 5.69 | 0.86 | 4.39 | 1 |
| `butt_TIG` | D | 69 / 5 | 0.36 | 192 | 111 | 90 | 9.67 | 1.88 | 3.23 | 5 |
| `butt_HFMI` | D | 151 / 4 | 0.33 | 196 | 118 | 90 | 10.33 | 2.25 | 3.66 | 6 |
| `transverse_AW` | E | 149 / 0 | 0.33 | 113 | 69 | 80 | 2.86 | 0.64 | 2.64 | 6 |
| `transverse_TIG` | E | 169 / 14 | 0.46 | 189 | 92 | 80 | 13.12 | 1.54 | 2.35 | 10 |
| `transverse_HFMI` | E | 44 / 0 | 0.32 | 184 | 113 | 80 | 12.18 | 2.80 | 4.55 | 4 |
| `tjoint_TIG` | E | 136 / 3 | 0.56 | 179 | 75 | 80 | 11.15 | 0.84 | 1.29 | 9 |
| `tjoint_HFMI` | E | 55 / 0 | 0.47 | 252 | 122 | 80 | 31.14 | 3.57 | 2.10 | 5 |
| `longitudinal_AW` | F1 | 354 / 22 | 0.29 | 94 | 60 | 63 | 3.33 | 0.86 | 3.17 | 20 |
| `longitudinal_TIG` | F1 | 131 / 31 | 0.50 | 143 | 67 | 63 | 11.69 | 1.20 | 3.58 | 7 |
| `longitudinal_HFMI` | F1 | 162 / 2 | 0.36 | 171 | 98 | 63 | 19.87 | 3.77 | 3.25 | 10 |
| `gusset_L50_AW` | E | 41 / 2 | 0.44 | 105 | 54 | 80 | 2.26 | 0.30 | 2.76 | 3 |
| `gusset_L120_AW` | F | 120 / 9 | 0.21 | 98 | 71 | 71 | 2.63 | 0.98 | 2.89 | 12 |
| `gusset_L300_AW` | F1 | 421 / 16 | 0.25 | 86 | 58 | 63 | 2.53 | 0.80 | 2.52 | 28 |
| `gusset_Lgt300_AW` | G | 78 / 7 | 0.24 | 61 | 43 | 50 | 1.84 | 0.61 | 2.80 | 6 |
| `cruciform_AW` | F | 16 / 3 | 0.33 | 97 | 58 | 71 | 2.55 | 0.56 | 3.93 | 1 |

Table 2. FATLAS welded-steel groups against the DNV-RP-C203 (2011) Table 2-1 in-air first segment (m = 3). For TIG and HFMI groups the life factor is against the as-welded class curve. Sources are the distinct FATLAS source ids in the group.

Class basis (C203 2011 Appendix A):
- Butt weld as welded: D.
- Transverse non-load-carrying attachment, t ≤ 25 mm: E.
- Longitudinal attachment by length: E (L ≤ 50 mm), F (≤ 120 mm), F1 (≤ 300 mm), G (> 300 mm).
- Cruciform, load-carrying, toe failure: F.

Assumptions, each recorded in the JSON:
- HCY T-joints are treated as non-load-carrying (E). If they are load-carrying, class F applies.
- HCY longitudinal attachments have no recorded length and are assigned F1.

![Welded steel](fatlas_welded_steel.png)

Figure 1. FATLAS welded-steel tests (CC BY 4.0) against the C203 class curves. Dashed lines are the test mean − 2 SD at m = 3. Open triangles are run-outs.

## Mooring chain

| Group | Failures | SD log N | Free m | Life factor vs studless, mean | Life factor vs studless, mean − 2 SD | Stress range (MPa) | Sources |
|---|---|---|---|---|---|---|---|
| `chain_all` | 176 | 0.42 | 1.47 | 3.23 | 0.47 | 37-152 | 3 |
| `chain_new` | 107 | 0.35 | 2.43 | 5.19 | 1.03 | 45-152 | 2 |
| `chain_corroded` | 69 | 0.29 | 1.42 | 1.55 | 0.41 | 37-75 | 2 |

Table 3. FATLAS chain tests (R3 to R5; corrosion grade 1 counts as new) against the studless T-N curve N = 6.0e10 S^-3 used in `mooring_resilience.screening`.

Limits of this comparison:
- **Area basis.** FATLAS records the stress range as given in its source spreadsheet and does not state the area basis. The comparison assumes the same nominal-area basis as the code curve. If the data use one bar, conversion to the nominal two-bar area halves stress. At slope 3 the life factors in Table 3 are upper bounds and the converted factors are one eighth as large.
- **Chain type.** FATLAS does not record whether the chain is studless or studlink. The studless curve, the lower of the two DNV-OS-E301 chain curves, is used.
- **Slope.** The tests span a narrow stress range and their free slope (1.4 to 2.4) is flatter than m = 3. The fixed-slope margins therefore apply near the tested 37 to 152 MPa band.
- **mooring_fatigue.** `mooring_fatigue.workflow` takes a caller-selected curve and has no default. Its `DNVGL-OS-E301:studless_chain` curve is the one in Table 3.
- **synthetic_rope_mooring_fatigue.** Its T-N inputs are for fibre rope, and FATLAS holds no rope data.

![Mooring chain](fatlas_mooring_chain.png)

Figure 2. FATLAS chain tests (CC BY 4.0) against the studless T-N curve.

### Corrosion grade

Lone et al. (engrXiv 2377, Table 4, base case, 154 tests, m = 3) fit the chain intercept as log a = 12.236 − 0.0514 λ − 0.0977 c, with λ the mean load (% MBL) and c the corrosion grade from 1 (as new) to 7 (severe). At λ = 20 and c = 1 their design intercept is 10.766, against 10.778 in E301. The screening keeps the E301 value and applies the factor 10^(−0.0977 (c − 1)): 0.51 at grade 4, 0.41 at grade 5 and 0.26 at grade 7.

- The FATLAS corroded characteristic (0.41) equals the factor at grade 5. This is a consistency check and not independent validation: most of the FATLAS chain rows come from the same test programmes, and they mix grades 2 to 7.
- The mean load effect is not applied. The factor assumes the 20 % MBL reference. At a lower mean load the fitted life is longer, and at a higher mean load it is shorter.
- The grade is a visual scale and has to be assigned by inspection.

## Crack growth

Code: `BS7910_LAWS` in `src/digitalmodel/fatigue/crack_growth.py` and `src/digitalmodel/fatigue/fatlas_growth_multiaxial.py`. Statistics: `fatlas_growth_multiaxial.json`. Data: Zhang et al., Scientific Data 10, 249 (2023), through FATLAS `dadn.csv`.

| Group | Points / series / sources | Rate ratio, median series | Rate ratio, highest series | Points above the law (%) |
|---|---|---|---|---|
| `low_alloy_air_air_simplified_upper` | 300 / 5 / 3 | 0.43 | 0.59 | 1 |
| `austenitic_air_air_simplified_upper` | 1111 / 40 / 9 | 0.28 | 1.64 | 4 |
| `precipitation_hardening_air_air_simplified_upper` | 558 / 14 / 3 | 1.02 | 4.50 | 55 |
| `ultra_high_strength_air_air_simplified_upper` | 1086 / 30 / 9 | 0.52 | 1.46 | 18 |
| `low_alloy_air_air_two_stage_upper` | 300 / 5 / 3 | 0.73 | 1.00 | 14 |
| `austenitic_air_air_two_stage_upper` | 1111 / 40 / 9 | 0.47 | 2.59 | 9 |
| `precipitation_hardening_air_air_two_stage_upper` | 558 / 14 / 3 | 1.70 | 7.30 | 73 |
| `ultra_high_strength_air_air_two_stage_upper` | 1086 / 30 / 9 | 0.90 | 2.42 | 46 |
| `precipitation_hardening_air_air_two_stage_mean_high_r` | 178 / 4 / 1 | 1.79 | 4.21 | 83 |
| `ultra_high_strength_air_air_two_stage_mean_high_r` | 110 / 3 / 2 | 2.59 | 9.89 | 100 |
| `low_alloy_seawater_air_simplified_upper` | 168 / 8 / 2 | 0.58 | 1.04 | 11 |

Table 4. Measured over predicted growth rate for AM steels. Ratios above 1 mean faster growth than the law. Each series counts once, by its mean log ratio. Points have ΔK ≥ 9.96 MPa√m (the air R < 0.5 stage transition) and da/dN ≤ 1e-6 m/cycle.

- **Laws.** Only the BS 7910 constants that an open publication quotes are included: the air upper curves (mean + 2 SD) for R < 0.5 from Devine et al. (2026), and the mean curves for R ≥ 0.5 in air and in seawater from Johnston (TWI). The standard was not consulted, and the other rows, including seawater with cathodic protection, are not included.
- **Checks.** The stage intersections reproduce the published transitions of 196 and 1,098 N/mm^1.5. The seawater-to-air ratios reproduce the published 1.7 and 3.6. For the upper air curve the intersection is 315 N/mm^1.5, while Devine et al. list 363. The intersection is used because the law is discontinuous at 363.
- **R ≥ 0.5 rows.** These compare with a mean curve, so ratios near 1 are expected. The groups hold 3 and 4 series.
- **Seawater row.** R is 0.1, and no open source for the BS 7910 seawater curve at R < 0.5 was found. The air curve is the comparator, so the row shows margin against air only.

## Multiaxial

Data: FATLAS `mx.csv`, welded steel under normal stress and torsion (H.C. Yildirim compilation and Winther et al., Int J Fatigue 209 (2026) 109580; both CC BY 4.0).

Method: for each specimen family, the uniaxial tests give a mean curve at m = 3 and the torsion tests one at m = 5 (at least 5 and 4 failures). Each combined test gives a life factor, test life over predicted life. Nominal stress ranges are used, all load ratios in a family are pooled, and run-outs of combined tests are left out, which biases the factors low. The predictions are means, so a factor of 1 is neutral and carries no design margin.

| Criterion and load group | Tests / families | Life factor, geometric mean | SD log life factor | Tests below 1 (%) |
|---|---|---|---|---|
| `damage_interaction_e1_frequency_shift` | 45 / 1 | 0.13 | 0.23 | 100 |
| `damage_interaction_e1_phase_90` | 72 / 8 | 0.20 | 0.32 | 99 |
| `damage_interaction_e1_phase_other` | 24 / 1 | 0.29 | 0.23 | 100 |
| `damage_interaction_e1_proportional` | 79 / 8 | 0.42 | 0.29 | 90 |
| `damage_interaction_e2_frequency_shift` | 45 / 1 | 0.09 | 0.23 | 100 |
| `damage_interaction_e2_phase_90` | 72 / 8 | 0.16 | 0.33 | 100 |
| `damage_interaction_e2_phase_other` | 24 / 1 | 0.21 | 0.23 | 100 |
| `damage_interaction_e2_proportional` | 79 / 8 | 0.34 | 0.31 | 92 |
| `findley_normalised_frequency_shift` | 45 / 1 | 0.46 | 0.26 | 93 |
| `findley_normalised_phase_90` | 76 / 9 | 0.81 | 0.41 | 63 |
| `findley_normalised_phase_other` | 24 / 1 | 0.98 | 0.25 | 62 |
| `findley_normalised_proportional` | 97 / 10 | 1.50 | 0.44 | 36 |
| `findley_raw_frequency_shift` | 45 / 1 | 0.14 | 0.26 | 100 |
| `findley_raw_phase_90` | 76 / 9 | 0.24 | 0.41 | 88 |
| `findley_raw_phase_other` | 24 / 1 | 0.30 | 0.25 | 100 |
| `findley_raw_proportional` | 97 / 10 | 0.46 | 0.44 | 80 |
| `principal_frequency_shift` | 45 / 1 | 0.26 | 0.26 | 100 |
| `principal_phase_90` | 76 / 9 | 0.50 | 0.41 | 78 |
| `principal_phase_other` | 24 / 1 | 0.55 | 0.25 | 79 |
| `principal_proportional` | 97 / 10 | 0.96 | 0.43 | 58 |
| `von_mises_frequency_shift` | 45 / 1 | 0.49 | 0.26 | 91 |
| `von_mises_phase_90` | 76 / 9 | 0.84 | 0.41 | 63 |
| `von_mises_phase_other` | 24 / 1 | 1.04 | 0.25 | 62 |
| `von_mises_proportional` | 97 / 10 | 1.56 | 0.44 | 35 |

Table 5. Multiaxial criteria on welded steel. Factors below 1 mean the criterion predicts too long a life.

- **Findley.** `findley_critical_plane` returns the raw Findley parameter, which is 0.672 of the stress range in uniaxial loading at k = 0.3. Used with a uniaxial S-N curve it predicts lives 3.3 times too long at m = 3. The new option `normalise_uniaxial=True` corrects this; the default is unchanged.
- **Damage interaction.** `multiaxial_damage_interaction` raises damages to the power 2. With exponent 2 the mean life factor is 0.34 in proportional loading, and with exponent 1 it is 0.42. The docstring attributes the form to IIW, which states the interaction in stress ratios; that attribution should be checked against the IIW text.
- **Non-proportional loading.** Every criterion loses margin at 90° phase and under frequency shift. The frequency-shift rows come from one specimen family.
