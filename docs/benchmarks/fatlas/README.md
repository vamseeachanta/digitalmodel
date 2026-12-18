# FATLAS benchmark: C203 S-N classes and chain T-N curves against test data

Issue: [#4920](https://github.com/vamseeachanta/digitalmodel/issues/4920).
Code: `src/digitalmodel/fatigue/fatlas_benchmark.py`. Tests: `tests/fatigue/test_fatlas_benchmark.py`.
Statistics: `fatlas_benchmark.json` (derived values only).

## Summary

- **As-welded steel.** For all 9 groups, the test mean lies above the DNV-RP-C203 (2011) Table 2-1 in-air class curve. Over life, that is 1.8 to 5.7 times the curve, at fixed slope m = 3. At the characteristic level (test mean minus 2 SD of log N), the pooled data fall below the class curve in all 8 groups (life factor 0.30 to 0.98). The pooled scatter is SD 0.21 to 0.44 in log N, which is wider than the scatter behind the C203 classes. So the characteristic shortfall reflects mixing different sources and steels, not a shifted mean. The largest shortfall is short longitudinal gussets (L ≤ 50 mm, class E): life factor 0.30 at the characteristic level, from 41 failures in 3 sources.
- **TIG-dressed and HFMI-treated welds** (R ≤ 0.15). The mean life is 9.7 to 31 times the as-welded class curve. At the characteristic level the factor is 0.84 to 1.88 for TIG and 2.25 to 3.77 for HFMI. C203 (2011) section 7 credits life improvement factors of up to 3.5 for TIG dressing and up to 4.0 for hammer peening. These pooled data support the TIG credit at the mean, but not at the characteristic level.
- **Weld classifier.** `weld_classification.classify_weld_detail` returns class E for every longitudinal gusset, because the class does not depend on attachment length. For gussets longer than 300 mm (C203 class G) the test mean life is 0.45 times the E curve. Class E therefore predicts lives 2.2 times longer than the test mean. A length input is recommended (follow-up).
- **Mooring chain (176 tests, 3 source labels).** The studless T-N curve in `mooring_resilience.screening` (a_D = 6.0e10, m = 3) lies below the test mean by a life factor of 3.23. It sits at the characteristic level of the new-chain tests (life factor 1.03), but above the corroded-chain characteristic (life factor 0.41).
- **Worked-example chain curve.** The chain curve in `structural.fatigue.worked_examples` (A = 1.55e15, m = 3, labelled DNVGL-OS-E301 Table 6-2) lies above all 176 chain failures. The test mean life is 1.25e-4 times that curve, so the curve predicts lives about 8,000 times longer than the tests. The value is not consistent with the studless curve used elsewhere in this repo, or with the test data, and needs checking against the standard (follow-up).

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
- **Area basis.** FATLAS records the stress range as given in its source spreadsheet and does not state the area basis. The comparison assumes the same nominal-area basis as the code curve. If the data are on a one-bar area basis instead, each margin in Table 3 is larger, so Table 3 is the lower bound.
- **Chain type.** FATLAS does not record whether the chain is studless or studlink. The studless curve, the lower of the two DNV-OS-E301 chain curves, is used.
- **Slope.** The tests span a narrow stress range and their free slope (1.4 to 2.4) is flatter than m = 3. The fixed-slope margins therefore apply near the tested 37 to 152 MPa band.
- **mooring_fatigue.** `mooring_fatigue.workflow` takes a caller-selected C203 class and has no built-in chain curve, so it has no default to benchmark.
- **synthetic_rope_mooring_fatigue.** Its T-N inputs are for fibre rope, and FATLAS holds no rope data.

![Mooring chain](fatlas_mooring_chain.png)

Figure 2. FATLAS chain tests (CC BY 4.0) against the studless T-N curve and the worked-example chain curve.

## Not covered

Items 4 (crack growth) and 5 (multiaxial) of #4920 are not done in this note:
- `crack_growth.py` takes caller-supplied Paris constants and has no BS 7910 default to benchmark.
- Multiaxial is left to a follow-up.
