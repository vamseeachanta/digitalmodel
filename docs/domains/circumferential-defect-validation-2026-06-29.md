# Circumferential / combined-loading metal-loss FFS — validation

**Module:** `src/digitalmodel/asset_integrity/circumferential_defect.py`
**Tests:** `tests/asset_integrity/test_circumferential_defect.py`
**Issue:** digitalmodel #1094 extension
**Date:** 2026-06-29

This module extends the existing corroded-pipe / longitudinal-LTA FFS work
(`corroded_pipe.py`, `dnv_rp_f101.py`) with the assessments that govern a
*circumferentially* extensive or axially-loaded metal-loss flaw. It imports the
DNV-RP-F101 single-defect primitive rather than duplicating it.

## Revision history

| Revision | Date | Change and reason |
|---|---|---|
| 1 | 2026-12-03 | The upper implementation interval is marked unqualified; table and polynomial pressure precision are distinguished to make the arithmetic reproducible. |

## What is implemented vs. stubbed

The direct cylinder polynomial agrees with all 21 rounded cylinder factors in
`tests/asset_integrity/test_data/API579.yml` from lambda 0 to 10. The repository
worked case at lambda 2 and Rt 0.75 also gives the recorded RSF of 0.887.
The cutoff at lambda 20 is an implementation choice; 10 < lambda <= 20 is an
unqualified implementation range, with no repository reference above 10.
Edition-specific source verification, level-specific applicability and
width/load acceptance remain open in [the source audit](asset-integrity/uniform-loss-source-audit-2026-10-06.md).

| # | Method | Status | Golden |
|---|--------|--------|--------|
| 1 | API 579-1 Part 5 longitudinal LTA RSF | Repository arithmetic regression | RSF = 0.8178 |
| 2 | API 579-1 Part 5 circumferential extent — net-section membrane RSF | **Implemented (verified)** | RSF_circ = 0.9001 |
| 3 | DNV-RP-F101 (October 2010) Sec. 4.3 combined loading (H1), Part A | **Checked against the 2010 edition text and Appendix A Example 3 (#1146)** | H1 0.47115 / 3.9301 N/mm2 (RP prints 0.4711 / 3.93); Sesam 171.642 / 163.306 bar (prints 171.6 / 163.31) |

---

## 1. API 579-1/ASME FFS-1 Part 5 longitudinal LTA RSF

Level-1/Level-2 cylindrical-shell metal-loss screen.

- Shell parameter: `lambda = 1.285 * s / sqrt(D * Tc)`
- The cylinder factor is `M_t = sum_{i=0..10} a_i * lambda^i`; the implementation
  permits `0 <= lambda <= 20`, but repository lookup agreement ends at 10.
  Results for `10 < lambda <= 20` are unqualified.
- Remaining-thickness ratio: `Rt = (tmm - FCA) / Tc`
- **RSF = Rt / (1 - (1/M_t)*(1 - Rt))**
- Accept if `RSF >= RSF_a` (default 0.90); else reduce MAWP: `MAWP_r = MAWP * RSF/RSF_a`.

### Part 5 cylinder Folias polynomial coefficients (a0..a10)

```
a0 =  1.0010
a1 = -0.014195
a2 =  0.29090
a3 = -0.096420
a4 =  0.020890
a5 = -0.0030540
a6 =  2.9570e-4
a7 = -1.8462e-5
a8 =  7.1553e-7
a9 = -1.5631e-8
a10 = 1.4656e-10
```

The coefficients are those implemented in `part5_folias_mt`. The negative
linear term produces a small dip near lambda 0.025. Neither the coefficient
attribution nor the cutoff is an edition-specific source qualification.
Independent decimal summation of the stored coefficients gives 1.00082544
at lambda 0.025 and 24.0275 at lambda 20; these off-table assertions check
arithmetic only. They do not extend the repository lookup reference range.

The closed-form comparison `sqrt(1 + 0.48 * lambda^2)` is a diagnostic
approximation, not a validation reference. The 15% relative band is selected
to cover its magnitude difference from the implemented polynomial on the
sampled interval 0.5 to 5.0 (maximum 14.3%, rounded upward). It establishes
neither an accuracy tolerance nor edition-specific agreement.

### Worked-case pressure precision

The fixture `tests/fixtures/test_vectors/structural/api579_lta.yaml` retains the
rounded table factor. Its pressure is calculated from
`RSF = 0.75 / (1 - 0.25 / 1.618)` and
`MAWPr = 2539 * RSF / 0.9`, without rounding RSF before multiplication.
The fixture pressure is 2,502.50 psi. The full polynomial instead gives
2,502.47 psi; its pressure assertion allows 0.005 psi, while the fixture
assertion separately allows 0.005 psi against the rounded-table calculation.
The stored fixture RSF of 0.887 is a three-decimal display value only.

### Golden (D=39 in, Tc=0.5, s=6, tmm=0.30, FCA=0 → Rt=0.60)

| Quantity | Value |
|----------|-------|
| lambda | 1.746 |
| M_t | 1.5019 |
| Rt | 0.60 |
| **RSF** | **0.8178** < 0.90 (rerate) |
| MAWP_r factor (RSF/0.90) | 0.9087 |

---

## 2. API 579-1 Part 5 circumferential extent — NET-SECTION membrane (VERIFIED)

> **IMPORTANT:** this is a **net-section / screening** solution for the axial
> (longitudinal-stress) capacity of a circumferentially extensive flaw. It is
> **NOT** a "circumferential Folias" and deliberately does **not** reuse the
> longitudinal `M_t` above. Labelled "net-section membrane RSF" in code + docs.

- Level-1 circumferential extent screen: `c <= 2*s*(E_L/E_C)` (E_L, E_C = weld joint efficiencies; 1.0 seamless).
- **RSF_circ = 1 - (d/t) * (c / (pi * Dm))**
- Allowable axial membrane stress = `RSF_circ * sigma_flow`.

### Golden (d/t = 0.40, 90° arc: c = 31.0 in, Dm = 39.5)

`RSF_circ = 1 - 0.40 * (31.0 / (pi * 39.5)) = ` **0.9001**.
(90° arc check: `pi*Dm/4 = 31.02 ≈ c`.)

---

## 3. DNV-RP-F101 (October 2010) Sec. 4.3 combined loading — Part A (#1146)

Internal pressure plus a superimposed **longitudinal compressive** stress
reduces the Part A pressure-only allowable by a factor `H1`:

```
theta = c / (pi D)
A_r   = 1 - (d/t) theta
H1    = (1 + sigma_L / (xi f_u A_r))
        / (1 - gamma_m / (2 xi A_r) * (1 - gamma_d (d/t)*) / (1 - gamma_d (d/t)*/Q))
p_corr,comp = p_corr * H1
```

`p_corr` is `dnv_rp_f101.dnv_f101_psf` (same `gamma_m`, `gamma_d`,
`epsilon_d`, `std_rel_depth`). `sigma_L` is negative in compression. `xi`, the
usage factor for longitudinal stress, is a required input (2010 Table 3-10:
0.90 / 0.85 / 0.80 for safety class low / normal / high). `dnv_f101_combined_loading(...)` reports the governing
allowable as `min(p_corr, p_corr,comp)`, because `H1` exceeds 1 at small
compression. Below the depth limit, zero `sigma_L` (0 or -0.0) is the Sec. 4.2 pressure-only case,
`H1 = 1`. Tensile `sigma_L` is outside the October 2010 RP: Sec. 1.7 (p.6)
excludes internal pressure combined with tensile longitudinal or bending
loads, Sec. 8.3 (p.25) refers to other documents for it, and on the tensile
side of Figs. 8-1 and 8-2 (p.26) the failure mode changes to a
circumferential break. The code reports the pressure-only value with flag
`DNV_F101_TENSILE_LONGITUDINAL_OUT_OF_SCOPE`; `acceptable` is None at or
above the MAOP and False below it.

The H1 form, `A_r` and `theta = c/(pi D)` were checked on 24 Dec 2026 against
the October 2010 edition (Sec. 1.14 symbols, Sec. 4.3, Table 3-10) and its
Appendix A Example 3: printed H1 0.4711 and p_corr,comp 3.93 N/mm2; the code
gives 0.47115 and 3.9301 N/mm2. Sec. 4.3 is valid for single defects only and
caps p_corr,comp at p_corr. H2 (tensile longitudinal stress) is defined in
Sec. 1.14; Secs. 4.3, 4.4 and 8.3 and Figs. 8-1/8-2 do not use it (pp.16-23
and 27-30 not checked). The compressive combined method was validated against
seven full-scale tests on 324 mm X52 pipe only, and its factors were not
derived from an explicit probabilistic calibration (Sec. 1.12, p.7). The
clause number in later editions is not checked.

`acceptable` is False below the MAOP. At or above it, it is True when the
factors come from the 2010 tables or the caller and no applicability flag is
raised, and None otherwise (2015 tables not checked against a held copy).
The code reference keeps the factor basis of `dnv_f101_psf` and adds
"H1 per DNV-RP-F101 (October 2010) Sec. 4.3".

The H1 denominator and compression checks compare the terms before
subtraction with the shared relative tolerance of 1e-9. An exact limit can
otherwise round to a positive capacity. A tensile stress still raises its
scope flag when the depth limit also applies. Nonzero inputs that convert
to zero and geometry outside the numeric range raise `ValueError`.

| Condition | Outcome | Flag |
|---|---|---|
| `A_r <= 0` (no remaining section) | ValueError | — |
| `gamma_d (d/t)* >= 1` | allowable 0, `factored_depth_limit` | `DNV_F101_FACTORED_DEPTH_GE_1` (from `dnv_f101_psf`) |
| H1 denominator `<= 0` (low `xi` for the defect) | allowable 0, `h1_denominator` | `DNV_F101_H1_DENOMINATOR_LE_0` |
| `sigma_L <= -xi f_u A_r` | allowable 0, `compression_limit` | `DNV_F101_COMPRESSION_LIMIT` |
| `c > L` | calculated, flagged | `DNV_F101_COMBINED_WIDTH_GT_LENGTH` |
| `sigma_L > 0` (tensile) | pressure-only value, no pass | `DNV_F101_TENSILE_LONGITUDINAL_OUT_OF_SCOPE` |

Before the factored-depth guard, the PSF ratio
`(1 - gamma_d (d/t)*) / (1 - gamma_d (d/t)* / Q)` failed in two ways. At
`gamma_d (d/t)* = Q` the denominator is zero (ZeroDivisionError). Strictly
above `Q` both terms are negative and the ratio is a positive, false
capacity. The old `DEEP` test fixture gave 4,380.47 psi and a pass at
4,000 psi (factored depth 1.115625, above Q = 1.0353195); the unfactored
intact capacity of that pipe is 3,457.17 psi. That fixture is the Sesam
geometry (D 812.8 mm, t 19.1 mm) with `d = 0.80 t`, `L = 60 mm`,
`sigma_L = -10 MPa` and further overrides: `c = 0.02 pi D`, f_u 495.26 MPa
(the displayed value), StD 0.075 and epsilon_d 1.0. The three changes
`d = 0.80 t`, `L = 60 mm` and `sigma_L = -10 MPa` alone, on the published
Sesam inputs, gave 4,376.44 psi and the same pass.
BSEE TAP 265AH Sec. 3.3 gives zero capacity for excessive factored depth.
The guard is in `dnv_f101_psf`, so the pressure-only Part A result no longer
gives that false pass either.

The guard tests `gamma_d (d/t)*` with `(d/t)*` as calculated. The 0.999
clip used to run first, so with `gamma_d = 1` and `(d/t)* >= 1` (for example
d/t 0.80, StD 0.10, epsilon_d 2.0) the guard saw 0.999 and returned
1,884.90 psi with no depth flag (#5749 review). That case now gives 0 and
`DNV_F101_FACTORED_DEPTH_GE_1`; combined loading uses the same value.

A decimal adjusted depth of 1 can round below 1 in binary: D 20, t 0.4,
d 0.3 in, StD 0.125, epsilon_d 2.0, gamma_d 1 gives
`(d/t)* = 0.9999999999999999`, and a strict `>= 1` test returned
2,428.57 psi with no depth flag and a pass at 1,000 psi (#5749 round 3).
Both functions now take the boundary decision from one helper,
`factored_depth_at_limit`: a factored depth within 1e-9 of 1, or above it,
is at the limit (allowable 0, depth flag, acceptance False).

Compression limit `xi f_u A_r` for the Sesam inputs, with
`A_r = 1 - (4.78 / 19.1) x 50.00 / (pi x 812.8) = 0.99509961` from the
published dimensions: 418.91146 MPa at xi 0.85 and 147.85110 MPa at xi 0.30.

### Check against the published worked example

DNV Sesam *RP-F101* user manual v1.0, Part A "combined loading" case,
figures 1, 2 and 6 (PDF pages 6, 8 and 14). Inputs as published:

| Input | Value |
|-------|-------|
| D / t / L | 812.8 / 19.1 / 200 mm |
| d (defect depth) | 4.78 mm (d/t = 0.25026178) |
| c (circumferential length of corroded region) | 50.00 mm (theta = 0.01958107) |
| StD[d/t] / epsilon_d | 0.078 / 0.964 |
| gamma_m / gamma_d / xi | 0.85 / 1.275 / 0.85 |
| f_u (design) | (530.90 - 15.00) x 0.960 = 495.264 MPa (displayed 495.26) |
| sigma_L (compressive longitudinal stress) | -190.00 MPa |

| Result | Printed | This code | Difference |
|---|---:|---:|---:|
| (d/t)* | — | 0.32545378 | — |
| p_corr (pure pressure), bar | 171.6 | 171.64228 | rounds to printed |
| p_corr,comp (combined), bar | 163.31 | 163.30600 | rounds to printed |
| H1 | 0.95169 (ratio of printed values) | 0.951432 | rounding of the printed pressures |

Both pressures are pinned in
`tests/asset_integrity/test_circumferential_defect.py`, at the printed
precision and at full precision. The full-precision strength 495.264 MPa is
used; the displayed 495.26 MPa gives 171.64089 and 163.30358 bar, and the
second value rounds to 163.30, not the printed 163.31.

The earlier fixture used rounded outputs as inputs (d/t 0.250, theta 0.020,
StD 0.075, epsilon_d 1.0) and gave 171.70 and 163.41 bar; its documented
171.71 bar was also mis-rounded. Those inputs are withdrawn. The ratio
alone (0.95167 against 0.95169) hid the pressure difference.

**Established 24 Dec 2026 (#1146):** the H1 form, `A_r`, `theta` and the
p_corr cap were read from the October 2010 edition (Sec. 4.3, equations
rendered from the PDF page, not the text layer). **Not established:** the
clause number and any change in the 2015, 2017 and 2019 editions (the Sesam
manual's "Sec. 3.7.4" is assumed to be a later-edition number). `xi` has no
default; the caller states it.

### Sources consulted

- DNV-RP-F101 *Corroded pipelines*, October 2010 (Sec. 1.14, Sec. 4.3, Table 3-10, Appendix A Example 3) — https://rules.dnv.com/docs/pdf/DNVPM/codes/docs/2010-10/RP-F101.pdf

- DNV Sesam *RP-F101* user manual (worked example; references "Sec. 3.7.4" without reproducing the equation) — https://sesam.dnv.com/download/userdocumentation/rp-f101-user-manual.pdf
- BSEE TAP report 265AH (BG/DNV background to RP-F101; Sec. 3.3 combined loading — equation is an image, text layer garbled) — https://www.bsee.gov/sites/bsee.gov/files/tap-technical-assessment-program//265ah.pdf
- ISOPE 1999 "Introduction and Background to DNV RP-F101" (background; no clean H1) — http://publications.isope.org/proceedings/ISOPE/ISOPE%201999/papers/I99v2p117.pdf

---

## Conventions

- Two `# ABOUTME:` lines on the module + test file.
- Result dataclasses (`Part5LongitudinalRSFResult`, `NetSectionCircumferentialResult`) follow the `CorrodedPipeResult` / `DNVF101Result` pattern (`method`, `details`, `code_reference`).
- `code_reference` from `digitalmodel.codes` (`API_579.label`, `DNV_RP_F101.label`).
- No pandas (numpy / stdlib `math` only — pandas FutureWarning is a CI error).
- `black --check` + `flake8 --select=E9,F63,F7,F82,F401,F811,F841` clean.
- Run: `PYTHONPATH=$PWD/src .venv/bin/python -m pytest tests/asset_integrity/test_circumferential_defect.py -p no:cacheprovider -o addopts="" -q`
