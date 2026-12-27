# Offshore hydrodynamics coverage map (R6)

**Two capabilities are GAP: a shared resonance margin against encounter peaks, and joint motion limits by vessel class and operation.** RAO input/output is STRONG. Most other first-order capabilities are PARTIAL. Five gap issues (G1, G2, G3, G5, G6) are open under [#1797](https://github.com/vamseeachanta/digitalmodel/issues/1797). The preview candidate G4 (pipelay dynamics) belongs to Domain 3 and is not opened here.

[Issue #1803](https://github.com/vamseeachanta/digitalmodel/issues/1803) · 2026-12-27. Inputs: R1 [standards inventory](../standards/hydrodynamics-inventory.yaml), R2 [academic references](../research/hydrodynamics-academic-references.md), R3 [industry practice](../research/hydrodynamics-industry-practice.md), R4 [outreach list](../marketing/hydrodynamics-linkedin-experts.yaml) (informational, never cited) and R5 [code audit](offshore-hydrodynamics-coverage-audit.md).

Status follows the R5 rubric. **OUT** marks a capability outside the #1797 charter. Academic numbers are R2 ids; industry numbers are R3 source ids. No clause is asserted: R1 records editions only, and each gap issue reads the governing clause from the edition in its fix PR. Module paths start at `src/digitalmodel/`.

## Coverage map

| Capability | Code | Status | Standards (R1) | Academic (R2) | Industry (R3) | Gap issue |
|---|---|---|---|---|---|---|
| Motion RAO input/output and interpolation | `orcawave/rao_processing.py` | STRONG | — | H1, H3 | H21 | — |
| Coupled motion RAO solve from coefficients | `hydrodynamics/capytaine/rao.py` | PARTIAL | DNV-RP-C205 | H3, H23 | H6, H13 | — |
| Diffraction and radiation solve | `hydrodynamics/capytaine/solver.py` | PARTIAL | DNV-RP-C205 | H3, H24 | H6, H12, H13 | — |
| Load RAOs and excitation extraction | `hydrodynamics/diffraction/solver/orcawave_data_extraction.py` | PARTIAL | DNV-RP-C205 | H2, H3 | H21 | G5 (#9112) |
| Added mass and damping storage and interchange | `hydrodynamics/coefficient_database.py`, `orcawave/hydro_coefficients.py` | PARTIAL | — | H3, H24 | H21 | G5 (#9112) |
| Wave spectra (PM, JONSWAP, Bretschneider) | `orcawave/wave_spectrum.py`, `hydrodynamics/wave_spectra.py` | PARTIAL | DNV-RP-C205; ISO 19901-1; API RP 2MET | H26, H27, H13 | — | G2 (#9110) |
| Response spectra, moments and short-term statistics | `orcawave/motion_statistics.py`, `hydrodynamics/seakeeping.py` | PARTIAL | DNV-RP-C205 | H28, H13, H16 | — | G2 (#9110) |
| Natural periods (heave, roll, pitch) | `naval_architecture/seakeeping.py`, `hydrodynamics/capytaine/screening.py` | PARTIAL | DNV-RP-F205 | H1, H4, H21 | H52 | G1 (#9109) |
| Encounter frequency | `naval_architecture/seakeeping.py` | PARTIAL | — | H4, H12 | — | G1 (#9109) |
| Resonance margin against encounter peaks | — | GAP | DNV-RP-F205; DNV-ST-N001 | H1, H4 | H38, H48 | G1 (#9109) |
| Single-criterion and crane-tip operability | `hydrodynamics/seakeeping.py`, `marine_ops/installation/operability.py`, `orcaflex/weather_window.py` | PARTIAL | DNV-ST-N001; DNV-RP-N103; API RP 2MET | H12, H16 | — | G3 (#9111) |
| Joint motion limits by vessel class and operation | — | GAP | DNV-ST-N001; DNV-RP-N103 | H12 | H29 | G3 (#9111) |
| Mean and slow drift | `orcawave/drift_forces.py` | PARTIAL | DNV-RP-C205; API RP 2SK | H35, H36 | H7, H22 | — |
| Vessel records, hull geometry and proxy RAOs | `orcawave/vessel_database.py`, `naval_architecture/hull_form.py` | PARTIAL | ITTC 7.5-02-07-02.1 | H4 | — | G6 (#9113) |
| Time-domain retardation (impulse response) | — | OUT | — | H22 | H22 | — |
| Sum-frequency and higher-order loads | — | OUT | — | H38, H40 | H7 | — |
| VIV screen (Domain 4) | `orcaflex/viv_screening.py` | OUT | — | H34 | — | — |
| Pipelay dynamics (Domain 3, preview G4) | `orcaflex/pipelay_analysis.py` | OUT | — | — | — | — |

Table 1. Coverage by charter capability. Status and code come from R5 at its audited source; rows without a gap issue have their remaining work in the R5 per-module review.

Two R5 findings have changed on main since the audit. The splash-zone sum (R5 P0) is fixed by #6306. `hydrodynamics/seakeeping.py` now integrates on the union of the spectrum grid and a nonuniform RAO grid, so RAO nodes no longer move. The six-decimal frequency keys in `hydrodynamics/coefficient_database.py` remain (G5).

## Standards cited

| Code | Publisher | Edition (R1) | Edition verified |
|---|---|---|---|
| DNV-RP-C205 | DNV | 2025-04, amended 2026-03 | true |
| ISO 19901-1 | ISO | ISO 19901-1:2026 | true |
| API RP 2MET | API | 2nd Ed, Nov 2019 | true |
| DNV-RP-F205 | DNV | 2019-09, amended 2021-09 | true |
| DNV-ST-N001 | DNV | 2023-12 | true |
| DNV-RP-N103 | DNV | 2017-07, amended 2021-09 | true |
| API RP 2SK | API | 4th Ed, Feb 2024 | true |
| ITTC 7.5-02-07-02.1 | ITTC | 2024, Revision 08 | true |

Table 2. Editions as recorded by R1. R1 establishes the edition, not clause compliance; ISO 19901-1:2026 was taken from the ISO page summary.

## Gap issues

Each issue names parent #1797 and is open: G1 #9109, G2 #9110, G3 #9111, G5 #9112, G6 #9113.

### G1 — Resonance margin against encounter peaks

- **Issue:** #9109
- **Priority:** P1
- **Parent:** #1797 (preview G1)
- **Scope:** Compare a natural period with a stated basis (dry, with added inertia, or solver-reported) against encounter-shifted wave peak periods, with an explicit operating margin. Reconcile the period bases in `naval_architecture/seakeeping.py`, `hydrodynamics/capytaine/screening.py` and `hydrodynamics/diffraction/report_computations.py`.
- **Acceptance:** One function returns period, basis, encounter peak and margin; tests cover each basis, head and following seas, and a period exactly on the margin edge.
- **Standards:** DNV-RP-F205 (2019-09, amended 2021-09); DNV-ST-N001 (2023-12). Margin criterion and clause not yet read; to be confirmed from the edition.
- **Academic:** H1, H4 (natural periods and encounter frequency); R3 H38 and R3 H48 (resonance checked against model tests).

### G2 — Spectral conventions across the two spectrum libraries

- **Issue:** #9110
- **Priority:** P1
- **Parent:** #1797 (preview G2; moments already exist, so the gap is the convention)
- **Scope:** State and test the band normalization of `orcawave/wave_spectrum.py` (analytical, finite-band loss) and `hydrodynamics/wave_spectra.py` (scaled to Hs²/16 on the band). R5 measured m0 1.0000 m² versus 0.9421 m² on one shared grid.
- **Acceptance:** m0, m2 and m4 compared on shared uniform and truncated grids, with the expected difference documented; callers name which convention they use.
- **Standards:** DNV-RP-C205 (2025-04, amended 2026-03); ISO 19901-1:2026.
- **Academic:** H26, H27 (spectral forms); H13, H28 (moments and statistics). Related open audit: #4275.

### G3 — Joint operability by sea state

- **Issue:** #9111
- **Priority:** P1
- **Parent:** #1797 (preview G3)
- **Scope:** In `vessel_seakeeping/workflow.py`, count a sea state as operable only when every axis limit passes in that state, with limits named by vessel class and operation. Related broader spec: #1771.
- **Acceptance:** A test with disjoint axis failures shows the joint percentage below the minimum per-axis percentage; limits load from a file with their source named.
- **Standards:** DNV-ST-N001 (2023-12); DNV-RP-N103 (2017-07, amended 2021-09). Limit values to be taken from a cited source, not invented.
- **Academic:** H12 (operability criteria); H16 (stochastic response).

### G5 — Coefficient round trip across storage and interchange

- **Issue:** #9112
- **Priority:** P1
- **Parent:** #1797
- **Scope:** `hydrodynamics/coefficient_database.py` keys frequencies to six decimals, so distinct close frequencies can collide. Round-trip a coupled 6×6 matrix and a complex load through storage and `orcawave/hydro_coefficients.py`.
- **Acceptance:** Two frequencies 1e-7 rad/s apart are kept or refused; units, axes, phase and missing entries survive the round trip.
- **Standards:** DNV-RP-C205 (2025-04, amended 2026-03), method detail unverified in R1.
- **Academic:** H3, H24 (added mass and damping); R3 H21 (format conversion).

### G6 — Fleet hull validation evidence

- **Issue:** #9113
- **Priority:** P2
- **Parent:** #1797
- **Scope:** Exercise batch validation, its summary, partial dimensions and rejected records in `naval_architecture/hull_form.py`. The four pitch-band cases in `tests/orcawave/test_audit_acceptance_values.py` stay with #2748.
- **Acceptance:** Tests reach `validate_drilling_rig_fleet` and `summarize_drilling_rig_hull_validation` with valid, partial and rejected records.
- **Standards:** ITTC 7.5-02-07-02.1 (2024, Revision 08) for model-test comparison data, if used.
- **Academic:** H4 (hull form and seakeeping).

## llm-wiki ingestion checklist

Each concept cites its R2 primary source. Chapter numbers for printed books remain unread (R2 limitation).

- [ ] Motion RAO versus load RAO — H1, H3
- [ ] Added mass and radiation damping — H3, H23, H24
- [ ] Pierson-Moskowitz spectrum — H26
- [ ] JONSWAP spectrum and peak enhancement — H27
- [ ] Spectral moments and Rayleigh amplitudes — H28, H13
- [ ] Strip theory for seakeeping — H21
- [ ] Encounter frequency and natural periods — H4, H12
- [ ] Mean drift (far-field) — H35
- [ ] Slow drift and the Newman approximation — H36, H35
- [ ] Impulse-response (retardation) formulation — H22
- [ ] Short-term extremes — H16, H28

## Appendix A. Preview candidates

The single-source preview `rao-hydrodynamics-mapping.md` named by #1797 is not in this repository's history, so this map stands alone. Its four candidates resolve as follows: G1 opens as above; G2 is reframed from moments (present in `orcawave/motion_statistics.py`) to conventions; G3 opens against the existing workflow, not a new module; G4 pipelay dynamics stays with Domain 3 (`orcaflex/pipelay_analysis.py`, #7300).
