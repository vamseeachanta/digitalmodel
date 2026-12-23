# Geotechnical engineering inventory for offshore wind foundations

Status: draft for owner review, 16 December 2026. Source: `src/digitalmodel/geotechnical/`.

## 1. Functions and the standard each follows

| Subcategory | Function (module) | Method | Standard or source as stated in the code | Verification held |
|---|---|---|---|---|
| Axial, clay | `skin_friction_clay`, `end_bearing_clay`, `axial_capacity` (`piles.py`); `alpha_method_capacity`, `alpha_method_capacity_multilayer` (`pile_capacity.py`) | Alpha method, alpha capped at 1.0; Nc = 9; plugged and unplugged tip compared, or the tip condition stated | API RP 2GEO (2011), alpha method | Unit tests; cross-check against groundhog (section 2) |
| Axial, sand | `sand_design_parameters`, `skin_friction_sand`, `end_bearing_sand` (`piles.py`) | f = min(beta sigma'v, f limit); q = min(Nq sigma'v, q limit) by density class; loose sand and silt refused | API RP 2GEO (2011) Sec. 8.1.4, Table 1 | Unit tests; cross-check against groundhog (section 2) |
| Axial load transfer | `clay_tz`, `clay_qz`, `clay_tz_kraft` (`py_curves.py`) | Caller-supplied t-z and Q-z tables; Kraft et al. (1981) shaft backbone | API RP 2GEO (2011) tables, conformance NOT_EVALUATED | Unit tests |
| Lateral, soft clay | `soft_clay_py`, `assemble_py_family`, `solve_lateral_pile` (`py_curves.py`) | Matlock (1970) static and cyclic p-y; Euler beam on nonlinear springs, secant iteration | OTC 1204 (1970) via public OpenPile notes; Hetenyi (1946) closed form as solver check | Unit tests; cross-check against openpile and published LPILE case (section 2) |
| Lateral, clay and sand points | `lateral_soil_response.py`, `lateral_soil_springs.py` | Matlock clay; API sand (tanh) with caller-supplied C1, C2, C3 | Public OpenPile notes; API edition and clause NOT_EVALUATED | Citation JSON and unit tests |
| Lateral, tabulated | `tabulated_py_curves.py` | Interpolation of supplied force-displacement tables into springs | None (construction only) | Unit tests |
| Lateral, large diameter | none | PISA rule-based model | Byrne et al. 2020; Burd et al. 2020 (Geotechnique 70(11)); DNV-ST-0126 refers to such methods | Missing: next block of work |
| Installation, driven | `simulate`, `uniform_pile`, `Hammer`, `SoilResistance` (`pile_drivability.py`) | Smith one-dimensional wave equation, energy ledger | FHWA GEC 12, Volume II, section 12.3 | Unit tests; energy balance |
| Installation and capacity, suction | `suction_anchor_capacity` (`anchors.py`) | Lower of plug uplift and wall pull-out, uniform clay | DNV-RP-E303 by title | Published checks in tests |
| Anchors, drag | `drag_anchor_capacity` (`anchors.py`) | Navy power law (NAVFAC) | NAVFAC SP-2209-OCN (2012), Eq 7-2; DNV-RP-E301 by title | Published checks in tests |
| Scour | `monopile_scour_depth_hec18`, `critical_current_velocity`, `rock_armour_thickness` (`scour.py`) | HEC-18 pier scour screen; critical current; armour stability number | FHWA HEC-18 (2012) 7.2; FHWA-RD-03-052; DNV-RP-0618 cited as reference only | Unit tests and table readback |
| Site investigation | `correct_cpt`, `normalise_cpt`, `ic_zone`, `undrained_strength`, `sand_state` (`cpt.py`) | CPTU correction, Robertson normalisation, Ic, Su from Nkt | Guide to Cone Penetration Testing, 7th ed. (2022) | Unit tests |
| Shallow foundations | `mudmat.py`, `mudmat_sizing.py` | Brinch Hansen bearing and sliding | DNV-RP-C212 | Published checks in tests |
| Jack-up footings | `spudcan.py` | Layered penetration | SNAME T&RB 5-5A; ISO 19905-1 (clauses to confirm) | Unit tests |
| Other | `liquefaction.py` (Seed and Idriss, Youd 2001), `slope_stability.py`, `soil_sensitivity.py`, `weak_pocket.py` | Screening | As stated per module | Unit tests |
| Parameters | `database.py`, `geotech_database.yaml` | Soil parameter rows with source and grade | Research note transcription | Schema tests |

Table 1. Geotechnical functions, methods and the standards named in the code.

Not covered by any function: ISO 19901-4 CPT-based axial methods, DNV-ST-0126
foundation checks, cyclic accumulation of monopile tilt, foundation stiffness
for natural frequency, suction bucket installation in sand.

## 2. Cross-checks on published cases

Adapter: `src/digitalmodel/geotechnical/crosscheck.py`. Tests:
`tests/geotechnical/test_crosscheck_open_source.py` (28 tests; 15 run openpile
and groundhog in a separate process through
`scripts/oss_pilots/geotech_gpl_worker.py` and skip unless
`DIGITALMODEL_GPL_PYTHON` is set, #5773).

Published case: University of Florida Bridge Software Institute,
*FB-MultiPier p-y Modeling Comparison: FB-MultiPier vs LPILE*, Example 2-3
(18 in square precast pile, soft clay, Matlock) and Example 2-2 soil (sand,
phi 32 deg). Inputs: 10 kips applied 10 ft above the mudline, 56.7 ft embedded,
Cu 400 psf, gamma 110 pcf, e50 0.02. Effective diameter 0.582 m from the
report's Deff = 2(td + tw)/pi. The report prints results as plots only; the
values below are read from its Figure 2.3. EI is not printed: the check assumes
the gross 18 in section (8,748 in^4) with E = 4,415 ksi, J = 0.5.

| Check | Quantity | digitalmodel | Library | Published (LPILE and FB-MultiPier) | Difference to library |
|---|---|---|---|---|---|
| Lateral, Example 2-3 | Head deflection | 50.5 mm (1.99 in) | openpile 51.6 mm (2.03 in) | About 2.0 to 2.1 in | -2.2 % |
| Lateral, Example 2-3 | Peak bending moment | 187.1 kN m (138.0 kip-ft) | openpile 185.0 kN m (136.4 kip-ft) | About 137 kip-ft | +1.1 % |
| Lateral, Example 2-3 | Depth of peak moment below the load | 17.1 ft | openpile 16.5 ft | About 17 to 18 ft | 0.6 ft |
| Lateral, Example 2-3 | Matlock p-y curve at 0.5, 2, 5 and 12 m | | openpile `matlock_1970` | | Largest gap 0.7 % of p ultimate |
| Lateral, 8 m monopile (illustrative), 1 MN at 30 m | Mudline deflection | 2.92 mm (Matlock); 9.13 mm (API table) | openpile `API_clay` 9.04 mm | None | API table +1.0 % |
| Lateral, same, 4 MN at 30 m | Mudline deflection / peak moment | 32.3 mm, 138.6 MN m (Matlock); 44.5 mm, 137.1 MN m (API table) | openpile 43.6 mm, 137.0 MN m | None | API table +2.0 %, +0.1 % |
| Axial clay, Example 2-3 soil, 17.28 m | Shaft / base / total | 556.2 / 45.9 / 602.0 kN | groundhog with alpha capped at 1.0: 556.2 / 45.9 / 602.0 kN | No axial result published | 0.0 % |
| Axial clay, same | Shaft / total | 556.2 / 602.0 kN | groundhog as released: 799.3 / 845.2 kN | | groundhog +40 % (no alpha cap) |
| Axial sand, Example 2-2 soil, 17.28 m, medium dense | Shaft / base / total | 1,621.6 / 1,330.6 / 2,952.2 kN | groundhog API RP 2GEO: 1,621.6 / 1,330.6 / 2,952.2 kN | No axial result published | 0.0 % |
| Axial sand, same, dense and very dense | Total | 4,635.1 and 5,578.3 kN | groundhog: 4,635.1 and 5,578.3 kN | | 0.0 % |

Table 2. Cross-check results. Monopile: 8 m diameter, 80 mm wall, steel, 40 m
embedded, uniform clay Su 60 kPa, gamma' 8 kN/m3, e50 0.01; an illustrative case,
not a published one. Axial cases use the published soil inputs only;
the source report publishes no axial capacity.

Findings:

1. Lateral: `soft_clay_py` with `solve_lateral_pile` agrees with openpile
   within 2.2 percent and with the published LPILE plot within its reading
   accuracy. The agreement depends on the assumed EI.
2. Curve form, monopile: openpile's `API_clay` model uses the API RP 2GEO
   piecewise-linear table, straight from the origin to 0.1 y50. The
   `soft_clay_py` uses the continuous Matlock cube root. With the same curve
   the two solvers agree within 2 percent. Between the two curve forms, the
   8 m monopile's mudline deflection differs by a factor of 3.1 at 1 MN,
   where displacement is about 0.015 y50. Both forms come from 0.3 to 0.6 m
   piles; neither is calibrated at monopile scale, which is why the PISA
   model is the next block of work.
3. Sign convention: `solve_lateral_pile` treats a positive head moment as acting
   against a positive head shear. A load above the mudline needs moment -P*e.
   The adapter does this; the docstring does not say it, and a direct caller can
   get a stiff, wrong answer.
4. Axial clay: the digitalmodel alpha method matches groundhog exactly once alpha is capped
   at 1.0. groundhog 0.15.0 does not apply the API RP 2GEO cap and returns
   alpha 1.97 at Su/sigma'v 0.064. This is a groundhog defect worth an upstream
   issue.
5. Axial sand: until 19 December 2026 `skin_friction_sand` and `end_bearing_sand`
   used K tan(phi - 5) and Nq without the API RP 2GEO limits. For a medium dense
   sand the total was 73 percent above the RP 2GEO value; base resistance was
   2.4 times. Both functions now take beta, f limit, Nq and q limit from
   Table 1 by relative density (#5168).

## 3. OrcaFlex benchmark

See `orcaflex-monopile-benchmark-plan.md`.
