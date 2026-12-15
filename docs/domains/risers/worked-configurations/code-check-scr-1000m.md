# SCR 1000 m worked configuration: API STD 2RD load-case screen

## Summary

The worked case `scr-1000m-8in` is screened with the unchanged engine `run_riser_screening` (code `API-STD-2RD`) for 3 walls, 4 static offsets, 3 load scenarios and 2 locations (72 rows). Criterion: utilisation ≤ 1.0 for burst, collapse and combined checks, with the design factors of Table 2 applied inside each utilisation. The base wall (18.263 mm) gives a governing utilisation of 0.492582 (combined, case `far/survival/hang-off`) against the limit 1.0. 0 of 72 rows exceed the limit 1.0. Inputs are generic and assumed for demonstration; the load multipliers are example values, not code load factors. Results are a screening tier only.

## Revision history

| Revision | Date | Change and reason |
| --- | --- | --- |
| 1 | 2026-12-12 | Units and the pressure datum are checked; the configured limit and exceedance count are applied consistently. Retained JSON keeps calculation precision. |

Table R1. Report revision history.

## Inputs

| Input | Value | Unit | Status | Source |
| --- | --- | --- | --- | --- |
| Material smys | 4.48e+08 | Pa | cited | src/digitalmodel/subsea/catenary_riser/models.py:101 STEEL_API_5L_X65 yield_strength 448 MPa |
| Material smts | 5.31e+08 | Pa | cited | src/digitalmodel/subsea/catenary_riser/models.py:102 STEEL_API_5L_X65 ultimate_strength 531 MPa |
| Material youngs_modulus | 2.07e+11 | Pa | cited | src/digitalmodel/subsea/catenary_riser/models.py:98 STEEL_API_5L_X65 youngs_modulus 207000 MPa |
| Material poissons_ratio | 0.3 | 1 | cited | src/digitalmodel/subsea/catenary_riser/models.py:99 STEEL_API_5L_X65 |
| Corrosion allowance | 0 | m | assumed | bare nominal wall, as in the static worked configuration |
| Design internal pressure | 2e+07 | Pa | assumed | scr-slwr-results.json inputs.pipe.internal_pressure_pa, applied at hang-off depth |
| Content density | 850 | kg/m3 | assumed | scr-slwr-results.json inputs.weight_basis.content_density_kg_m3 |
| Seawater density | 1025 | kg/m3 | assumed | scr-slwr-results.json inputs.weight_basis.seawater_density_kg_m3 |
| Gravity | 9.80665 | m/s2 | assumed | scr-slwr-results.json inputs.weight_basis.gravity_m_s2 |
| Depth below surface, hang-off | 0 | m | assumed | surface hang-off; the static results record no hang-off depth |
| Depth below surface, touchdown | 1000 | m | assumed | scr-slwr-results.json inputs.water_depth_m |
| Load multiplier, operating | 1 | 1 | assumed | example multiplier on static effective tension and moment; not a code load factor |
| Load multiplier, extreme | 1.2 | 1 | assumed | example multiplier on static effective tension and moment; not a code load factor |
| Load multiplier, survival | 1.5 | 1 | assumed | example multiplier on static effective tension and moment; not a code load factor |
| Utilisation limit | 1 | 1 | cited | src/digitalmodel/subsea/riser/riser_case_screening.py:116 PASS when max utilisation <= 1.0 |
| Outer diameter | 0.219075 | m | assumed | scr-slwr-results.json inputs.pipe (generic nominal 8 in) |
| Wall steps | 15.875, 18.263, 22.225 | mm | assumed | scr-slwr-results.json sensitivity (generic nominal steps) |
| Submerged weight, H and Ttop per wall and offset | see JSON | N/m, N | cited | scr-slwr-results.json sensitivity[].stress_comparisons (static screen results) |

Table 1. Inputs with unit, status and source. The static results keep their uniform 20 MPa / 0 MPa pressure pair; the depth-dependent pressures here are applied only in this screen.

## Design factors and where the code holds them

| Factor or formula | Value | Source line |
| --- | --- | --- |
| burst design factor f_d | 0.8 | `api_std_2rd.py:95` (src/digitalmodel/structural/analysis/wall_thickness_codes/api_std_2rd.py) |
| collapse design factor f_c | 0.6 | `api_std_2rd.py:135` (src/digitalmodel/structural/analysis/wall_thickness_codes/api_std_2rd.py) |
| combined base design factor F_d | 0.8 | `api_std_2rd.py:38` (src/digitalmodel/structural/analysis/wall_thickness_codes/api_std_2rd.py) |
| burst resistance p_b = 0.45 (SMYS + SMTS) ln(OD/ID) | formula | `api_std_2rd.py:93` (src/digitalmodel/structural/analysis/wall_thickness_codes/api_std_2rd.py) |
| collapse resistance p_c = p_el p_y / sqrt(p_el^2 + p_y^2) | formula | `api_std_2rd.py:133` (src/digitalmodel/structural/analysis/wall_thickness_codes/api_std_2rd.py) |
| combined correction F_d_corr = sqrt(F_d^2 - (p_net/p_b)^2) | formula | `api_std_2rd.py:196` (src/digitalmodel/structural/analysis/wall_thickness_codes/api_std_2rd.py) |
| yield tension T_y = SMYS A | formula | `api_std_2rd.py:188` (src/digitalmodel/structural/analysis/wall_thickness_codes/api_std_2rd.py) |
| first-yield moment M_y = (pi/4) SMYS (OD - t)^2 t | formula | `api_std_2rd.py:60` (src/digitalmodel/structural/analysis/wall_thickness_codes/api_std_2rd.py) |
| utilisation limit 1.0 | 1 | `riser_case_screening.py:116` (src/digitalmodel/subsea/riser/riser_case_screening.py) |

Table 2. Factors applied by the registered API STD 2RD strategy. The strategy applies the same factors to every case; the scenario name is a label and does not select a limit-state factor. The code carries no clause number for these factors, so none is restated here. The engine status uses its fixed limit 1.0; this report classifies the engine utilisations against the configured limit in Table 1.

## Burst and collapse

| Wall step | Wall (mm) | Location | Depth (m) | p_i (MPa) | p_e (MPa) | Burst (1) | Collapse (1) |
| --- | --- | --- | --- | --- | --- | --- | --- |
| thinner | 15.875 | hang-off | 0 | 20 | 0 | 0.362442 | 0 |
| thinner | 15.875 | touchdown | 1000 | 28.3357 | 10.0518 | 0.331342 | 0.275578 |
| base | 18.263 | hang-off | 0 | 20 | 0 | 0.311122 | 0 |
| base | 18.263 | touchdown | 1000 | 28.3357 | 10.0518 | 0.284425 | 0.233121 |
| thicker | 22.225 | hang-off | 0 | 20 | 0 | 0.250238 | 0 |
| thicker | 22.225 | touchdown | 1000 | 28.3357 | 10.0518 | 0.228765 | 0.187649 |

Table 3. Pressure checks per wall and location; limit 1.0. Pressures are not scaled by the load multiplier, and internal content head is measured from the hang-off depth. These values hold for every offset and scenario.

## Combined tension and moment

| Offset | Scenario | Location | Multiplier | T base (kN) | M base (kN·m) | Combined thinner (1) | Combined base (1) | Combined thicker (1) |
| --- | --- | --- | --- | --- | --- | --- | --- | --- |
| near | operating | hang-off | 1 | 1009.49 | 2.44686 | 0.271892 | 0.269654 | 0.268143 |
| near | operating | touchdown | 1 | 283.265 | 31.0762 | 0.232243 | 0.227917 | 0.223103 |
| near | extreme | hang-off | 1.2 | 1211.39 | 2.93623 | 0.326271 | 0.323585 | 0.321771 |
| near | extreme | touchdown | 1.2 | 339.918 | 37.2914 | 0.278692 | 0.273501 | 0.267724 |
| near | survival | hang-off | 1.5 | 1514.23 | 3.67029 | 0.407838 | 0.404482 | 0.402214 |
| near | survival | touchdown | 1.5 | 424.897 | 46.6143 | 0.348365 | 0.341876 | 0.334655 |
| zero | operating | hang-off | 1 | 1103.72 | 2.72781 | 0.297546 | 0.295092 | 0.29343 |
| zero | operating | touchdown | 1 | 377.495 | 23.319 | 0.216089 | 0.212689 | 0.209035 |
| zero | extreme | hang-off | 1.2 | 1324.46 | 3.27337 | 0.357055 | 0.35411 | 0.352116 |
| zero | extreme | touchdown | 1.2 | 452.994 | 27.9828 | 0.259307 | 0.255227 | 0.250842 |
| zero | survival | hang-off | 1.5 | 1655.58 | 4.09171 | 0.446319 | 0.442638 | 0.440145 |
| zero | survival | touchdown | 1.5 | 566.242 | 34.9784 | 0.324134 | 0.319033 | 0.313552 |
| far | operating | hang-off | 1 | 1230.33 | 2.93154 | 0.331108 | 0.328388 | 0.326554 |
| far | operating | touchdown | 1 | 504.102 | 17.4623 | 0.217955 | 0.215202 | 0.21241 |
| far | extreme | hang-off | 1.2 | 1476.4 | 3.51785 | 0.39733 | 0.394066 | 0.391865 |
| far | extreme | touchdown | 1.2 | 604.922 | 20.9548 | 0.261546 | 0.258242 | 0.254891 |
| far | survival | hang-off | 1.5 | 1845.49 | 4.39731 | 0.496662 | 0.492582 | 0.489831 |
| far | survival | touchdown | 1.5 | 756.153 | 26.1935 | 0.326933 | 0.322802 | 0.318614 |
| cross | operating | hang-off | 1 | 1105.66 | 2.73219 | 0.298066 | 0.295608 | 0.293944 |
| cross | operating | touchdown | 1 | 379.432 | 23.1999 | 0.215966 | 0.212579 | 0.208943 |
| cross | extreme | hang-off | 1.2 | 1326.79 | 3.27863 | 0.35768 | 0.35473 | 0.352733 |
| cross | extreme | touchdown | 1.2 | 455.318 | 27.8399 | 0.259159 | 0.255095 | 0.250731 |
| cross | survival | hang-off | 1.5 | 1658.49 | 4.09829 | 0.4471 | 0.443412 | 0.440917 |
| cross | survival | touchdown | 1.5 | 569.148 | 34.7999 | 0.323949 | 0.318869 | 0.313414 |

Table 4. Linear interaction (|T|/T_y + |M|/M_y)/F_d_corr per case and location; limit 1.0. T is static effective tension without pressure end force (engine convention); the moment M = EIκ, with second moment of area π(OD⁴ − ID⁴)/64, is derived.

## Wall sensitivity

| Wall step | Wall (mm) | Governing utilisation (1) | Governing case | Check | Change against base (%) |
| --- | --- | --- | --- | --- | --- |
| thinner | 15.875 | 0.496662 | far/survival/hang-off | combined | +0.8 |
| base | 18.263 | 0.492582 | far/survival/hang-off | combined | 0.0 |
| thicker | 22.225 | 0.489831 | far/survival/hang-off | combined | -0.6 |

Table 5. Governing utilisation over 24 cases per wall and its change against the base wall. Static tensions and weight change with each wall, as recorded in the static results. A percentage is n/a when the base utilisation is unbounded or zero.

![Wall sensitivity bar chart](figures/code-check-scr-1000m-wall-sensitivity.svg)

Figure 1. Governing utilisation per wall step; dashed line is the limit 1.0.

![scr-1000m-8in elevation schematic](figures/scr-1000m-8in.svg)

Figure 2. Zero-offset elevation of the case from the static worked configuration; the labelled hang-off and touchdown points are the two screened locations.

## Comparator

Each of the 72 rows is recomputed with `math` only: p_b = 0.45 (SMYS + SMTS) ln(OD/ID), burst = (p_i − p_e)/(0.80 p_b), collapse = p_e/(0.60 p_c) with p_c = p_el p_y/√(p_el² + p_y²), and combined = (|T|/T_y + |M|/M_y)/√(0.80² − ((p_i − p_e)/p_b)²). Criterion: relative difference ≤ 1e-9. Maximum relative difference: 3.11e-16; status pass. The test file recomputes the section loads and the three checks again from the static results without importing the builder's comparator. The comparator uses the same formulas as the strategy, so it establishes implementation agreement, not the correctness of those formulas against the standard.

## Scope and what is not established

- DNV-ST-F201 is not applied in this screen. The registered DNV-ST-F201 strategy holds pressure containment and combined checks only (`dnv_st_f201.py:128`) and no collapse check; the remaining DNV-ST-F201 scope is tracked in [#878](https://github.com/vamseeachanta/digitalmodel/issues/878).
- Sag bend: for an SCR the static results carry no separate sag-bend section; in the cable model the sag bend coincides with touchdown (T = H, κ = w/H), so the touchdown rows represent it.
- Hang-off curvature is the cable curvature w H/Ttop²; flex-joint or stress-joint moments are not established; joint stiffness and vessel motions are absent.
- Dynamic response, fatigue and VIV are not established; wave, current and vessel-motion inputs are absent.
- Other worked cases (SCR 1500 m and 2000 m, three SLWR cases) and TTR cases are not covered; TTR worked results are not present in the repository.
- Compliance with a named edition of API STD 2RD is not established; the strategy carries no edition or clause reference for its factors.

## Reproduce

Run from the repository root in the existing environment; no network access is required.

```bash
PYTHONPATH=src uv run --no-sync python scripts/riser_capability/build_riser_code_check_worked_configurations.py
PYTHONPATH=src uv run --no-sync python scripts/riser_capability/build_riser_code_check_worked_configurations.py --check
PYTHONPATH=src uv run --no-sync python -m pytest tests/riser_capability/test_riser_code_check_worked_configurations.py -q
```

Full rows are in [code-check-scr-1000m-results.json](code-check-scr-1000m-results.json); inputs are in
[code-check-scr-1000m-8in.yml](../../../../examples/workflows/riser-worked-configurations/code-check-scr-1000m-8in.yml).

## Run-it-yourself prompt

> In this repository, read the engineering register, the static worked-configuration results and the API STD 2RD strategy. Rerun the code-check builder, its --check mode and its tests with the commands above. Change one assumed input in the YAML (for example a load multiplier or the hang-off depth), regenerate, and compare the governing utilisation against an independent math-only hand calculation. Name every missing qualification. Use no project data, network, commits or pushes.
