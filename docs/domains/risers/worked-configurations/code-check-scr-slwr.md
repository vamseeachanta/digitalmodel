# API STD 2RD, "Dynamic Risers for Floating Production Systems": worked SCR and SLWR load-case screen

The highest utilisation is **0.774169** for collapse on `slwr-2500m-12in` at 21.438 mm (`near/operating/touchdown`). 0 of 540 rows exceed the limit 1.0. The criterion is utilisation ≤ 1.0 for each of burst, collapse and combined loading. Independent arithmetic comparison status is **pass**.

## Revision history

| Revision | Date | What changed and why |
| --- | --- | --- |
| 0 | 2026-12-14 | Six worked SCR and SLWR configurations replace the single-case screen. |
| 1 | 2026-12-14 | Pressure scope, standard title and factor source references clarified to bound the screen. |
| 2 | 2026-12-16 | Use collapse resistance for net external pressure in the combined check. |

Table R1. Report issues and their basis.

## Wall sensitivity

| Configuration | Step | Wall (mm) | Max (1) | Offset / scenario / location | Check | Change (%) |
| --- | --- | --- | --- | --- | --- | --- |
| scr-1000m-8in | thinner | 15.875 | 0.496662 | far/survival/hang-off | combined | +0.8 |
| scr-1000m-8in | base | 18.263 | 0.492582 | far/survival/hang-off | combined | 0.0 |
| scr-1000m-8in | thicker | 22.225 | 0.489831 | far/survival/hang-off | combined | -0.6 |
| scr-1500m-10in | thinner | 18.263 | 0.734665 | far/survival/hang-off | combined | +1.2 |
| scr-1500m-10in | base | 21.438 | 0.725958 | far/survival/hang-off | combined | 0.0 |
| scr-1500m-10in | thicker | 25.400 | 0.721447 | far/survival/hang-off | combined | -0.6 |
| scr-2000m-12in | thinner | 21.438 | 0.619335 | near/operating/touchdown | collapse | -4.9 |
| scr-2000m-12in | base | 25.400 | 0.651481 | far/survival/hang-off | combined | 0.0 |
| scr-2000m-12in | thicker | 28.575 | 0.694661 | far/survival/hang-off | combined | +6.6 |
| slwr-1500m-8in | thinner | 15.875 | 0.491887 | far/survival/hang-off | combined | +0.8 |
| slwr-1500m-8in | base | 18.263 | 0.488069 | far/survival/hang-off | combined | 0.0 |
| slwr-1500m-8in | thicker | 22.225 | 0.485641 | far/survival/hang-off | combined | -0.5 |
| slwr-2000m-10in | thinner | 18.263 | 0.655359 | far/survival/hang-off | combined | +1.2 |
| slwr-2000m-10in | base | 21.438 | 0.647731 | far/survival/hang-off | combined | 0.0 |
| slwr-2000m-10in | thicker | 25.400 | 0.643845 | far/survival/hang-off | combined | -0.6 |
| slwr-2500m-12in | thinner | 21.438 | 0.774169 | near/operating/touchdown | collapse | +23.7 |
| slwr-2500m-12in | base | 25.400 | 0.625785 | near/operating/touchdown | collapse | 0.0 |
| slwr-2500m-12in | thicker | 28.575 | 0.582794 | far/survival/hang-off | combined | -6.9 |

Table 1. Maximum utilisation over every check, offset, scenario and location per wall against 1.0. The first case in static offset and scenario order represents tied maxima. Change is 100 × (maximum / base maximum − 1). A zero or unbounded base gives n/a.

![Change in governing utilisation by wall](figures/code-check-scr-slwr-wall-sensitivity.svg)

Figure 1. Percentage changes for the neighbouring walls. Each wall uses its own static weight and tensions. An unbounded change has a label only.

## Inputs and factors

| Input | Value | Unit | Status | Source |
| --- | --- | --- | --- | --- |
| Material smys | 4.48e+08 | Pa | cited | src/digitalmodel/subsea/catenary_riser/models.py:101 STEEL_API_5L_X65 yield_strength 448 MPa |
| Material smts | 5.31e+08 | Pa | cited | src/digitalmodel/subsea/catenary_riser/models.py:102 STEEL_API_5L_X65 ultimate_strength 531 MPa |
| Material youngs_modulus | 2.07e+11 | Pa | cited | src/digitalmodel/subsea/catenary_riser/models.py:98 STEEL_API_5L_X65 youngs_modulus 207000 MPa |
| Material poissons_ratio | 0.3 | 1 | cited | src/digitalmodel/subsea/catenary_riser/models.py:99 STEEL_API_5L_X65 |
| Corrosion allowance | 0 | m | assumed | bare nominal wall, as in the static worked configuration |
| Design internal pressure | 2e+07 | Pa | assumed | scr-slwr-results.json inputs.pipe.internal_pressure_pa, applied at hang-off depth |
| Seawater density | 1025 | kg/m3 | assumed | scr-slwr-results.json inputs.weight_basis.seawater_density_kg_m3 |
| Gravity | 9.80665 | m/s2 | assumed | scr-slwr-results.json inputs.weight_basis.gravity_m_s2 |
| Hang-off depth | 0 | m | assumed | surface datum of the static worked shapes |
| Load multiplier, operating | 1 | 1 | assumed | illustrative multiplier on static effective tension and moment |
| Load multiplier, extreme | 1.2 | 1 | assumed | illustrative multiplier on static effective tension and moment |
| Load multiplier, survival | 1.5 | 1 | assumed | illustrative multiplier on static effective tension and moment |
| Utilisation limit | 1 | 1 | cited | src/digitalmodel/subsea/riser/riser_case_screening.py:116 PASS when max utilisation <= 1.0 |
| Comparison tolerance | 1e-09 | 1 | assumed | numerical agreement target for independent arithmetic on the same inputs |

Table 2. Shared inputs for nominal API 5L X65 walls. The assumed multipliers scale static effective tension and bending moment only. They do not select code factors.

| Static input | Unit | Status | Source within each case |
| --- | --- | --- | --- |
| water depth | m | assumed | inputs.water_depth_m |
| content density | kg/m3 | assumed | inputs.weight_basis.content_density_kg_m3 |
| outer diameter | m | assumed | inputs.pipe.outer_diameter_m |
| wall | m | assumed | sensitivity[].wall_thickness_m |
| weight | N/m | cited | sensitivity[].submerged_weight_n_m |
| offset | m | assumed | offset_results[].offset_m and sensitivity[].stress_comparisons[].offset_m |
| tension | N | cited | offset_results[] and sensitivity[].stress_comparisons[] (top and horizontal), offset_results[].touchdown_effective_tension_n |
| curvature | 1/m | cited | offset_results[] (touchdown_curvature_per_m and sag_curvature_per_m) |
| elevation | m | cited | offset_results[].shape (arc length, horizontal distance, elevation above seabed) |

Table 3. Field references in [the static results](scr-slwr-results.json). The pressure head uses each case’s content density, including zero for the empty-pipe proxy.

| Configuration | OD (mm) | Depth (m) | Content (kg/m³) | Near / zero / far / cross (m) |
| --- | --- | --- | --- | --- |
| scr-1000m-8in | 219.075 | 1000 | 850 | -50 / 0 / 50 / (0, 50) |
| scr-1500m-10in | 273.050 | 1500 | 850 | -75 / 0 / 75 / (0, 75) |
| scr-2000m-12in | 323.850 | 2000 | 0 | -100 / 0 / 100 / (0, 100) |
| slwr-1500m-8in | 219.075 | 1500 | 850 | -75 / 0 / 75 / (0, 75) |
| slwr-2000m-10in | 273.050 | 2000 | 850 | -100 / 0 / 100 / (0, 100) |
| slwr-2500m-12in | 323.850 | 2500 | 0 | -125 / 0 / 125 / (0, 125) |

Table 4. Assumed geometry, contents and offsets. Cross is a horizontal (x, y) vector.

| Factor or formula | Unit | Source line |
| --- | --- | --- |
| burst design factor f_d | 1 | [`api_std_2rd.py:112`](../../../../src/digitalmodel/structural/analysis/wall_thickness_codes/api_std_2rd.py#L112) |
| collapse design factor f_c | 1 | [`api_std_2rd.py:158`](../../../../src/digitalmodel/structural/analysis/wall_thickness_codes/api_std_2rd.py#L158) |
| combined base design factor F_d | 1 | [`api_std_2rd.py:47`](../../../../src/digitalmodel/structural/analysis/wall_thickness_codes/api_std_2rd.py#L47) |
| burst resistance p_b = 0.45 (SMYS + SMTS) ln(OD/ID) | Pa | [`api_std_2rd.py:110`](../../../../src/digitalmodel/structural/analysis/wall_thickness_codes/api_std_2rd.py#L110) |
| collapse resistance p_c = p_el p_y / sqrt(p_el^2 + p_y^2) | Pa | [`api_std_2rd.py:147`](../../../../src/digitalmodel/structural/analysis/wall_thickness_codes/api_std_2rd.py#L147) |
| combined pressure capacity p_capacity = p_b for p_net ≥ 0, otherwise p_c | Pa | [`api_std_2rd.py:230`](../../../../src/digitalmodel/structural/analysis/wall_thickness_codes/api_std_2rd.py#L230) |
| combined correction F_d_corr = sqrt(max(0, F_d² − (p_net/p_capacity)²)) | 1 | [`api_std_2rd.py:241`](../../../../src/digitalmodel/structural/analysis/wall_thickness_codes/api_std_2rd.py#L241) |
| yield tension T_y = SMYS A | N | [`api_std_2rd.py:222`](../../../../src/digitalmodel/structural/analysis/wall_thickness_codes/api_std_2rd.py#L222) |
| first-yield moment M_y = (π/4) SMYS (OD − t)² t | N·m | [`api_std_2rd.py:69`](../../../../src/digitalmodel/structural/analysis/wall_thickness_codes/api_std_2rd.py#L69) |
| utilisation limit 1.0 | 1 | [`riser_case_screening.py:118`](../../../../src/digitalmodel/subsea/riser/riser_case_screening.py#L118) |

Table 5. Cited dimensionless factors and equations in the API STD 2RD strategy. All scenarios use the same factors. Design factors are identified by symbol and source line without reproducing their values. The engine uses its fixed limit for status. This report applies the Table 2 limit.

## Loads and pressure by location

The repository's `run_riser_screening` workflow runs once per wall. Hang-off uses the static top tension and
κ = w H / Ttop², where w is submerged weight per length and H is horizontal tension. The base wall uses
the recorded touchdown tension and curvature and the SLWR sag curvature. The sag tension is H. For the
neighbouring walls, the static summaries give H and w. At each horizontal tangent T = H and κ = w / H,
following [the static cable equations](../../../../scripts/riser_capability/build_scr_slwr_worked_configurations.py#L13).
The SCR sag bend coincides with touchdown and shares its row. The static moment is M = EIκ with
`I = π (OD⁴ − ID⁴) / 64`. The combined check uses effective tension without pressure end force.

At depth z below the surface, internal pressure is p₀ + ρ_content g (z − z_hang-off) and external pressure
is ρ_seawater g z. The hang-off pressure is p₀. Touchdown is at water depth. SLWR sag depth is water
depth minus the interior minimum elevation of each offset shape. The selected grid coordinates match
across the three walls, so uniform scaling of the segment weights preserves the inextensible shape.
When external pressure exceeds internal pressure, the engine retains a negative burst utilisation.
The collapse check uses the full external pressure.
Combined loading is checked only at the design internal pressure plus the content head,
including for the empty-pipe proxy with zero content density. Depressurised combined loading is not screened.

### scr-1000m-8in

<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 650 280" role="img">
<title>scr-1000m-8in zero-offset elevation</title>
<g stroke="currentColor" fill="none">
<path d="M50 35.0 H600 M50 245 H600" stroke-dasharray="4 4"/>
<polyline points="80.0,35.0 81.9,40.2 83.8,45.3 85.7,50.3 87.7,55.3 89.6,60.1 91.5,64.8 93.4,69.5 95.3,74.1 97.2,78.5 99.1,82.9 101.0,87.2 103.0,91.5 104.9,95.6 106.8,99.7 108.7,103.7 110.6,107.6 112.5,111.4 114.4,115.2 116.4,118.9 118.3,122.5 120.2,126.0 122.1,129.5 124.0,132.9 125.9,136.3 127.8,139.5 129.8,142.7 131.7,145.9 133.6,149.0 135.5,152.0 137.4,154.9 139.3,157.8 141.2,160.7 143.1,163.4 145.1,166.1 147.0,168.8 148.9,171.4 150.8,173.9 152.7,176.4 154.6,178.8 156.5,181.2 158.5,183.6 160.4,185.8 162.3,188.0 164.2,190.2 166.1,192.3 168.0,194.4 169.9,196.4 171.8,198.4 173.8,200.3 175.7,202.2 177.6,204.0 179.5,205.8 181.4,207.5 183.3,209.2 185.2,210.9 187.2,212.5 189.1,214.1 191.0,215.6 192.9,217.0 194.8,218.5 196.7,219.9 198.6,221.2 200.5,222.5 202.5,223.8 204.4,225.0 206.3,226.2 208.2,227.4 210.1,228.5 212.0,229.6 213.9,230.6 215.9,231.6 217.8,232.5 219.7,233.5 221.6,234.3 223.5,235.2 225.4,236.0 227.3,236.8 229.3,237.5 231.2,238.2 233.1,238.9 235.0,239.5 236.9,240.1 238.8,240.7 240.7,241.2 242.6,241.7 244.6,242.2 246.5,242.6 248.4,243.0 250.3,243.3 252.2,243.6 254.1,243.9 256.0,244.2 258.0,244.4 259.9,244.6 261.8,244.7 263.7,244.8 265.6,244.9 267.5,245.0 269.4,245.0" stroke-width="2.5"/></g>
<g fill="currentColor" font-family="sans-serif" font-size="15">
<text x="600" y="26.0" text-anchor="end">Surface</text>
<text x="600" y="268" text-anchor="end">Seabed at 1000 m depth</text>
<circle cx="80.0" cy="35.0" r="4"/>
<text x="87.0" y="26.0">Hang-off</text>
<circle cx="269.4" cy="245.0" r="4"/>
<text x="276.4" y="236.0">Touchdown</text>
</g>
</svg>

Figure 2. [Zero-offset elevation](figures/scr-1000m-8in.svg) at equal scales. The markers identify the screened locations.

| Location | Offset | Depth (m) | Internal (MPa) | External (MPa) | Burst (1) | Collapse (1) | F_d_corr (1) |
| --- | --- | --- | --- | --- | --- | --- | --- |
| hang-off | all | 0.000 | 20 | 0 | 0.362442 / 0.311122 / 0.250238 | 0 / 0 / 0 | 0.745605 / 0.760296 / 0.774548 |
| touchdown | all | 1000.000 | 28.3357 | 10.0518 | 0.331342 / 0.284425 / 0.228765 | 0.275578 / 0.233121 / 0.187649 | 0.754809 / 0.766959 / 0.778785 |

Table 6a. Pressure checks for all three scenarios, limit 1.0. Each triplet gives thinner / base / thicker.

| Offset | Location | Scenario | Base T (kN) | Base M (kN·m) | Thinner (1) | Base (1) | Thicker (1) |
| --- | --- | --- | --- | --- | --- | --- | --- |
| near | hang-off | operating | 1009.49 | 2.44686 | 0.271892 | 0.269654 | 0.268143 |
| near | hang-off | extreme | 1211.39 | 2.93623 | 0.326271 | 0.323585 | 0.321771 |
| near | hang-off | survival | 1514.23 | 3.67029 | 0.407838 | 0.404482 | 0.402214 |
| near | touchdown | operating | 283.265 | 31.0762 | 0.232243 | 0.227917 | 0.223103 |
| near | touchdown | extreme | 339.918 | 37.2914 | 0.278692 | 0.273501 | 0.267724 |
| near | touchdown | survival | 424.897 | 46.6143 | 0.348365 | 0.341876 | 0.334655 |
| zero | hang-off | operating | 1103.72 | 2.72781 | 0.297546 | 0.295092 | 0.29343 |
| zero | hang-off | extreme | 1324.46 | 3.27337 | 0.357055 | 0.35411 | 0.352116 |
| zero | hang-off | survival | 1655.58 | 4.09171 | 0.446319 | 0.442638 | 0.440145 |
| zero | touchdown | operating | 377.495 | 23.3189 | 0.216089 | 0.212689 | 0.209035 |
| zero | touchdown | extreme | 452.994 | 27.9827 | 0.259307 | 0.255226 | 0.250842 |
| zero | touchdown | survival | 566.242 | 34.9784 | 0.324134 | 0.319033 | 0.313552 |
| far | hang-off | operating | 1230.33 | 2.93154 | 0.331108 | 0.328388 | 0.326554 |
| far | hang-off | extreme | 1476.4 | 3.51785 | 0.39733 | 0.394066 | 0.391865 |
| far | hang-off | survival | 1845.49 | 4.39731 | 0.496662 | 0.492582 | 0.489831 |
| far | touchdown | operating | 504.102 | 17.4623 | 0.217955 | 0.215201 | 0.21241 |
| far | touchdown | extreme | 604.922 | 20.9547 | 0.261546 | 0.258242 | 0.254891 |
| far | touchdown | survival | 756.153 | 26.1934 | 0.326933 | 0.322802 | 0.318614 |
| cross | hang-off | operating | 1105.66 | 2.73219 | 0.298066 | 0.295608 | 0.293944 |
| cross | hang-off | extreme | 1326.79 | 3.27863 | 0.35768 | 0.35473 | 0.352733 |
| cross | hang-off | survival | 1658.49 | 4.09829 | 0.4471 | 0.443412 | 0.440917 |
| cross | touchdown | operating | 379.432 | 23.1999 | 0.215966 | 0.212579 | 0.208943 |
| cross | touchdown | extreme | 455.318 | 27.8399 | 0.259159 | 0.255095 | 0.250731 |
| cross | touchdown | survival | 569.148 | 34.7998 | 0.323949 | 0.318868 | 0.313414 |

Table 6b. Combined utilisation at factored loads, limit 1.0. The results JSON gives the tension, curvature, moment and corrected design factor for every wall.

### scr-1500m-10in

<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 650 280" role="img">
<title>scr-1500m-10in zero-offset elevation</title>
<g stroke="currentColor" fill="none">
<path d="M50 35.0 H600 M50 245 H600" stroke-dasharray="4 4"/>
<polyline points="80.0,35.0 81.9,40.2 83.8,45.3 85.7,50.3 87.7,55.3 89.6,60.1 91.5,64.8 93.4,69.5 95.3,74.1 97.2,78.5 99.1,82.9 101.0,87.2 103.0,91.5 104.9,95.6 106.8,99.7 108.7,103.7 110.6,107.6 112.5,111.4 114.4,115.2 116.4,118.9 118.3,122.5 120.2,126.0 122.1,129.5 124.0,132.9 125.9,136.3 127.8,139.5 129.8,142.7 131.7,145.9 133.6,149.0 135.5,152.0 137.4,154.9 139.3,157.8 141.2,160.7 143.1,163.4 145.1,166.1 147.0,168.8 148.9,171.4 150.8,173.9 152.7,176.4 154.6,178.8 156.5,181.2 158.5,183.6 160.4,185.8 162.3,188.0 164.2,190.2 166.1,192.3 168.0,194.4 169.9,196.4 171.8,198.4 173.8,200.3 175.7,202.2 177.6,204.0 179.5,205.8 181.4,207.5 183.3,209.2 185.2,210.9 187.2,212.5 189.1,214.1 191.0,215.6 192.9,217.0 194.8,218.5 196.7,219.9 198.6,221.2 200.5,222.5 202.5,223.8 204.4,225.0 206.3,226.2 208.2,227.4 210.1,228.5 212.0,229.6 213.9,230.6 215.9,231.6 217.8,232.5 219.7,233.5 221.6,234.3 223.5,235.2 225.4,236.0 227.3,236.8 229.3,237.5 231.2,238.2 233.1,238.9 235.0,239.5 236.9,240.1 238.8,240.7 240.7,241.2 242.6,241.7 244.6,242.2 246.5,242.6 248.4,243.0 250.3,243.3 252.2,243.6 254.1,243.9 256.0,244.2 258.0,244.4 259.9,244.6 261.8,244.7 263.7,244.8 265.6,244.9 267.5,245.0 269.4,245.0" stroke-width="2.5"/></g>
<g fill="currentColor" font-family="sans-serif" font-size="15">
<text x="600" y="26.0" text-anchor="end">Surface</text>
<text x="600" y="268" text-anchor="end">Seabed at 1500 m depth</text>
<circle cx="80.0" cy="35.0" r="4"/>
<text x="87.0" y="26.0">Hang-off</text>
<circle cx="269.4" cy="245.0" r="4"/>
<text x="276.4" y="236.0">Touchdown</text>
</g>
</svg>

Figure 3. [Zero-offset elevation](figures/scr-1500m-10in.svg) at equal scales. The markers identify the screened locations.

| Location | Offset | Depth (m) | Internal (MPa) | External (MPa) | Burst (1) | Collapse (1) | F_d_corr (1) |
| --- | --- | --- | --- | --- | --- | --- | --- |
| hang-off | all | 0.000 | 20 | 0 | 0.395161 / 0.332206 / 0.27567 | 0 / 0 / 0 | 0.734889 / 0.754565 / 0.769002 |
| touchdown | all | 1500.000 | 32.5035 | 15.0777 | 0.344299 / 0.289447 / 0.240188 | 0.458157 / 0.375008 / 0.309209 | 0.751088 / 0.765755 / 0.776581 |

Table 7a. Pressure checks for all three scenarios, limit 1.0. Each triplet gives thinner / base / thicker.

| Offset | Location | Scenario | Base T (kN) | Base M (kN·m) | Thinner (1) | Base (1) | Thicker (1) |
| --- | --- | --- | --- | --- | --- | --- | --- |
| near | hang-off | operating | 2215.99 | 3.76288 | 0.402048 | 0.397279 | 0.394807 |
| near | hang-off | extreme | 2659.19 | 4.51545 | 0.482458 | 0.476735 | 0.473768 |
| near | hang-off | survival | 3323.99 | 5.64432 | 0.603073 | 0.595919 | 0.59221 |
| near | touchdown | operating | 621.811 | 47.7901 | 0.242044 | 0.237648 | 0.234137 |
| near | touchdown | extreme | 746.173 | 57.3481 | 0.290453 | 0.285178 | 0.280965 |
| near | touchdown | survival | 932.716 | 71.6851 | 0.363066 | 0.356472 | 0.351206 |
| zero | hang-off | operating | 2422.84 | 4.19493 | 0.43981 | 0.434587 | 0.431877 |
| zero | hang-off | extreme | 2907.41 | 5.03392 | 0.527771 | 0.521504 | 0.518253 |
| zero | hang-off | survival | 3634.26 | 6.2924 | 0.659714 | 0.651881 | 0.647816 |
| zero | touchdown | operating | 828.661 | 35.8609 | 0.244166 | 0.240608 | 0.237932 |
| zero | touchdown | extreme | 994.393 | 43.033 | 0.293 | 0.288729 | 0.285518 |
| zero | touchdown | survival | 1242.99 | 53.7913 | 0.36625 | 0.360911 | 0.356898 |
| far | hang-off | operating | 2700.76 | 4.50825 | 0.489777 | 0.483972 | 0.480965 |
| far | hang-off | extreme | 3240.91 | 5.4099 | 0.587732 | 0.580766 | 0.577158 |
| far | hang-off | survival | 4051.14 | 6.76238 | 0.734665 | 0.725958 | 0.721447 |
| far | touchdown | operating | 1106.58 | 26.8542 | 0.266799 | 0.263784 | 0.261726 |
| far | touchdown | extreme | 1327.9 | 32.225 | 0.320159 | 0.316541 | 0.314071 |
| far | touchdown | survival | 1659.87 | 40.2813 | 0.400199 | 0.395676 | 0.392589 |
| cross | hang-off | operating | 2427.09 | 4.2017 | 0.440581 | 0.435348 | 0.432633 |
| cross | hang-off | extreme | 2912.51 | 5.04204 | 0.528697 | 0.522417 | 0.519159 |
| cross | hang-off | survival | 3640.64 | 6.30255 | 0.660872 | 0.653022 | 0.648949 |
| cross | touchdown | operating | 832.913 | 35.6777 | 0.244385 | 0.240838 | 0.238175 |
| cross | touchdown | extreme | 999.496 | 42.8133 | 0.293262 | 0.289006 | 0.285811 |
| cross | touchdown | survival | 1249.37 | 53.5166 | 0.366578 | 0.361257 | 0.357263 |

Table 7b. Combined utilisation at factored loads, limit 1.0. The results JSON gives the tension, curvature, moment and corrected design factor for every wall.

### scr-2000m-12in

<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 650 280" role="img">
<title>scr-2000m-12in zero-offset elevation</title>
<g stroke="currentColor" fill="none">
<path d="M50 35.0 H600 M50 245 H600" stroke-dasharray="4 4"/>
<polyline points="80.0,35.0 81.9,40.2 83.8,45.3 85.7,50.3 87.7,55.3 89.6,60.1 91.5,64.8 93.4,69.5 95.3,74.1 97.2,78.5 99.1,82.9 101.0,87.2 103.0,91.5 104.9,95.6 106.8,99.7 108.7,103.7 110.6,107.6 112.5,111.4 114.4,115.2 116.4,118.9 118.3,122.5 120.2,126.0 122.1,129.5 124.0,132.9 125.9,136.3 127.8,139.5 129.8,142.7 131.7,145.9 133.6,149.0 135.5,152.0 137.4,154.9 139.3,157.8 141.2,160.7 143.1,163.4 145.1,166.1 147.0,168.8 148.9,171.4 150.8,173.9 152.7,176.4 154.6,178.8 156.5,181.2 158.5,183.6 160.4,185.8 162.3,188.0 164.2,190.2 166.1,192.3 168.0,194.4 169.9,196.4 171.8,198.4 173.8,200.3 175.7,202.2 177.6,204.0 179.5,205.8 181.4,207.5 183.3,209.2 185.2,210.9 187.2,212.5 189.1,214.1 191.0,215.6 192.9,217.0 194.8,218.5 196.7,219.9 198.6,221.2 200.5,222.5 202.5,223.8 204.4,225.0 206.3,226.2 208.2,227.4 210.1,228.5 212.0,229.6 213.9,230.6 215.9,231.6 217.8,232.5 219.7,233.5 221.6,234.3 223.5,235.2 225.4,236.0 227.3,236.8 229.3,237.5 231.2,238.2 233.1,238.9 235.0,239.5 236.9,240.1 238.8,240.7 240.7,241.2 242.6,241.7 244.6,242.2 246.5,242.6 248.4,243.0 250.3,243.3 252.2,243.6 254.1,243.9 256.0,244.2 258.0,244.4 259.9,244.6 261.8,244.7 263.7,244.8 265.6,244.9 267.5,245.0 269.4,245.0" stroke-width="2.5"/></g>
<g fill="currentColor" font-family="sans-serif" font-size="15">
<text x="600" y="26.0" text-anchor="end">Surface</text>
<text x="600" y="268" text-anchor="end">Seabed at 2000 m depth</text>
<circle cx="80.0" cy="35.0" r="4"/>
<text x="87.0" y="26.0">Hang-off</text>
<circle cx="269.4" cy="245.0" r="4"/>
<text x="276.4" y="236.0">Touchdown</text>
</g>
</svg>

Figure 4. [Zero-offset elevation](figures/scr-2000m-12in.svg) at equal scales. The markers identify the screened locations.

| Location | Offset | Depth (m) | Internal (MPa) | External (MPa) | Burst (1) | Collapse (1) | F_d_corr (1) |
| --- | --- | --- | --- | --- | --- | --- | --- |
| hang-off | all | 0.000 | 20 | 0 | 0.399577 / 0.332584 / 0.292277 | 0 / 0 / 0 | 0.73336 / 0.754459 / 0.765067 |
| touchdown | all | 2000.000 | 20 | 20.1036 | -0.00207046 / -0.00172332 / -0.00151447 | 0.619335 / 0.500628 / 0.437162 | 0.799998 / 0.799999 / 0.799999 |

Table 8a. Pressure checks for all three scenarios, limit 1.0. Each triplet gives thinner / base / thicker.

| Offset | Location | Scenario | Base T (kN) | Base M (kN·m) | Thinner (1) | Base (1) | Thicker (1) |
| --- | --- | --- | --- | --- | --- | --- | --- |
| near | hang-off | operating | 2795.02 | 5.58012 | 0.317079 | 0.35652 | 0.380136 |
| near | hang-off | extreme | 3354.02 | 6.69614 | 0.380495 | 0.427824 | 0.456163 |
| near | hang-off | survival | 4192.53 | 8.37018 | 0.475618 | 0.53478 | 0.570204 |
| near | touchdown | operating | 784.286 | 70.8702 | 0.191588 | 0.20317 | 0.209902 |
| near | touchdown | extreme | 941.143 | 85.0443 | 0.229905 | 0.243804 | 0.251883 |
| near | touchdown | survival | 1176.43 | 106.305 | 0.287382 | 0.304755 | 0.314853 |
| zero | hang-off | operating | 3055.92 | 6.22086 | 0.346884 | 0.389999 | 0.415815 |
| zero | hang-off | extreme | 3667.1 | 7.46503 | 0.416261 | 0.467999 | 0.498978 |
| zero | hang-off | survival | 4583.88 | 9.33129 | 0.520326 | 0.584998 | 0.623723 |
| zero | touchdown | operating | 1045.19 | 53.1794 | 0.189808 | 0.205958 | 0.215485 |
| zero | touchdown | extreme | 1254.23 | 63.8153 | 0.227769 | 0.24715 | 0.258582 |
| zero | touchdown | survival | 1567.79 | 79.7692 | 0.284712 | 0.308938 | 0.323227 |
| far | hang-off | operating | 3406.46 | 6.6855 | 0.386243 | 0.434321 | 0.463107 |
| far | hang-off | extreme | 4087.75 | 8.0226 | 0.463492 | 0.521185 | 0.555729 |
| far | hang-off | survival | 5109.69 | 10.0282 | 0.579365 | 0.651481 | 0.694661 |
| far | touchdown | operating | 1395.73 | 39.8232 | 0.203947 | 0.226055 | 0.239196 |
| far | touchdown | extreme | 1674.88 | 47.7879 | 0.244736 | 0.271266 | 0.287036 |
| far | touchdown | survival | 2093.59 | 59.7349 | 0.30592 | 0.339083 | 0.358794 |
| cross | hang-off | operating | 3061.28 | 6.23088 | 0.347492 | 0.390681 | 0.416544 |
| cross | hang-off | extreme | 3673.54 | 7.47706 | 0.41699 | 0.468818 | 0.499852 |
| cross | hang-off | survival | 4591.92 | 9.34632 | 0.521238 | 0.586022 | 0.624815 |
| cross | touchdown | operating | 1050.55 | 52.9079 | 0.189918 | 0.20616 | 0.215743 |
| cross | touchdown | extreme | 1260.66 | 63.4895 | 0.227901 | 0.247392 | 0.258892 |
| cross | touchdown | survival | 1575.83 | 79.3619 | 0.284876 | 0.30924 | 0.323615 |

Table 8b. Combined utilisation at factored loads, limit 1.0. The results JSON gives the tension, curvature, moment and corrected design factor for every wall.

### slwr-1500m-8in

<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 650 280" role="img">
<title>slwr-1500m-8in zero-offset elevation</title>
<g stroke="currentColor" fill="none">
<path d="M50 35.5 H600 M50 245 H600" stroke-dasharray="4 4"/>
<polyline points="80.0,35.5 82.5,46.9 85.1,58.2 87.8,69.5 90.7,80.8 93.8,92.0 97.1,103.2 100.6,114.3 104.3,125.3 108.4,136.2 112.8,147.0 117.5,157.7 122.7,168.1 128.5,178.2 134.8,187.9 142.0,197.1 150.0,205.6 159.0,213.0 169.0,218.8 180.0,222.7 191.5,224.0 194.5,224.0 197.4,223.7 200.4,223.3 203.3,222.6 206.2,221.9 209.0,220.9 211.8,219.8 214.5,218.6 217.1,217.3 219.7,215.8 222.2,214.2 224.7,212.5 227.1,210.7 229.4,208.8 231.6,206.9 233.8,204.9 235.9,202.8 238.0,200.6 239.9,198.4 241.9,196.1 245.7,191.6 249.7,187.2 253.8,182.8 258.0,178.6 262.4,174.6 266.9,170.7 271.5,166.9 276.3,163.3 281.2,160.0 286.2,156.8 291.4,153.8 296.7,151.1 302.1,148.7 307.6,146.5 313.3,144.6 319.0,143.1 324.9,141.8 330.8,141.0 336.7,140.4 342.6,140.2 349.5,140.5 356.3,141.2 363.0,142.4 369.6,144.0 376.2,146.0 382.6,148.4 388.8,151.2 394.9,154.4 400.8,157.8 406.5,161.6 412.0,165.6 417.4,169.8 422.6,174.3 427.6,179.0 432.4,183.8 437.1,188.8 441.6,193.9 445.9,199.2 450.1,204.6 454.2,210.1 456.2,212.8 458.4,215.5 460.5,218.2 462.8,220.7 465.1,223.2 467.5,225.6 470.0,228.0 472.6,230.2 475.3,232.3 478.1,234.3 480.9,236.2 483.9,237.9 486.9,239.5 490.0,240.9 493.2,242.1 496.5,243.1 499.8,243.9 503.2,244.5 506.6,244.9 510.0,245.0" stroke-width="2.5"/></g>
<g fill="currentColor" font-family="sans-serif" font-size="15">
<text x="600" y="26.5" text-anchor="end">Surface</text>
<text x="600" y="268" text-anchor="end">Seabed at 1500 m depth</text>
<circle cx="80.0" cy="35.5" r="4"/>
<text x="87.0" y="26.5">Hang-off</text>
<circle cx="191.5" cy="224.0" r="4"/>
<text x="159.5" y="197.0">Sag bend</text>
<circle cx="510.0" cy="245.0" r="4"/>
<text x="517.0" y="236.0">Touchdown</text>
</g>
</svg>

Figure 5. [Zero-offset elevation](figures/slwr-1500m-8in.svg) at equal scales. The markers identify the screened locations.

| Location | Offset | Depth (m) | Internal (MPa) | External (MPa) | Burst (1) | Collapse (1) | F_d_corr (1) |
| --- | --- | --- | --- | --- | --- | --- | --- |
| hang-off | all | 0.000 | 20 | 0 | 0.362442 / 0.311122 / 0.250238 | 0 / 0 / 0 | 0.745605 / 0.760296 / 0.774548 |
| sag bend | near | 1366.165 | 31.3879 | 13.7324 | 0.319954 / 0.27465 / 0.220903 | 0.376486 / 0.318481 / 0.256359 | 0.757947 / 0.769235 / 0.780237 |
| touchdown | all | 1500.000 | 32.5035 | 15.0777 | 0.315792 / 0.271077 / 0.218029 | 0.413368 / 0.349681 / 0.281473 | 0.759063 / 0.770046 / 0.780754 |
| sag bend | zero | 1350.000 | 31.2531 | 13.57 | 0.320457 / 0.275081 / 0.22125 | 0.372031 / 0.314713 / 0.253326 | 0.757811 / 0.769137 / 0.780174 |
| sag bend | far | 1332.574 | 31.1079 | 13.3948 | 0.320999 / 0.275546 / 0.221624 | 0.367229 / 0.31065 / 0.250056 | 0.757664 / 0.76903 / 0.780106 |
| sag bend | cross | 1349.836 | 31.2518 | 13.5683 | 0.320462 / 0.275086 / 0.221253 | 0.371986 / 0.314675 / 0.253295 | 0.757809 / 0.769136 / 0.780173 |

Table 9a. Pressure checks for all three scenarios, limit 1.0. Each triplet gives thinner / base / thicker.

| Offset | Location | Scenario | Base T (kN) | Base M (kN·m) | Thinner (1) | Base (1) | Thicker (1) |
| --- | --- | --- | --- | --- | --- | --- | --- |
| near | hang-off | operating | 1231.1 | 1.38786 | 0.323239 | 0.320749 | 0.319176 |
| near | hang-off | extreme | 1477.32 | 1.66543 | 0.387887 | 0.384899 | 0.383011 |
| near | hang-off | survival | 1846.65 | 2.08179 | 0.484858 | 0.481124 | 0.478764 |
| near | sag bend | operating | 238.953 | 36.839 | 0.249719 | 0.244993 | 0.239591 |
| near | sag bend | extreme | 286.744 | 44.2068 | 0.299663 | 0.293992 | 0.28751 |
| near | sag bend | survival | 358.43 | 55.2585 | 0.374579 | 0.36749 | 0.359387 |
| near | touchdown | operating | 238.953 | 36.839 | 0.249352 | 0.244735 | 0.239433 |
| near | touchdown | extreme | 286.744 | 44.2068 | 0.299223 | 0.293682 | 0.287319 |
| near | touchdown | survival | 358.43 | 55.2585 | 0.374028 | 0.367103 | 0.359149 |
| zero | hang-off | operating | 1237.75 | 1.47865 | 0.325418 | 0.322904 | 0.321309 |
| zero | hang-off | extreme | 1485.3 | 1.77438 | 0.390501 | 0.387485 | 0.385571 |
| zero | hang-off | survival | 1856.62 | 2.21797 | 0.488127 | 0.484357 | 0.481964 |
| zero | sag bend | operating | 257.342 | 34.2066 | 0.240873 | 0.236449 | 0.231422 |
| zero | sag bend | extreme | 308.81 | 41.048 | 0.289047 | 0.283739 | 0.277707 |
| zero | sag bend | survival | 386.013 | 51.3099 | 0.361309 | 0.354673 | 0.347134 |
| zero | touchdown | operating | 257.342 | 34.2066 | 0.240475 | 0.23617 | 0.231251 |
| zero | touchdown | extreme | 308.81 | 41.048 | 0.288571 | 0.283404 | 0.277501 |
| zero | touchdown | survival | 386.013 | 51.3099 | 0.360713 | 0.354255 | 0.346876 |
| far | hang-off | operating | 1245.52 | 1.5762 | 0.327924 | 0.325379 | 0.323761 |
| far | hang-off | extreme | 1494.62 | 1.89144 | 0.393509 | 0.390455 | 0.388513 |
| far | hang-off | survival | 1868.28 | 2.3643 | 0.491887 | 0.488069 | 0.485641 |
| far | sag bend | operating | 277.774 | 31.6905 | 0.233141 | 0.229003 | 0.224335 |
| far | sag bend | extreme | 333.329 | 38.0286 | 0.279769 | 0.274803 | 0.269202 |
| far | sag bend | survival | 416.661 | 47.5357 | 0.349711 | 0.343504 | 0.336502 |
| far | touchdown | operating | 277.774 | 31.6905 | 0.232711 | 0.228701 | 0.224148 |
| far | touchdown | extreme | 333.329 | 38.0286 | 0.279253 | 0.274441 | 0.268978 |
| far | touchdown | survival | 416.661 | 47.5357 | 0.349066 | 0.343051 | 0.336223 |
| cross | hang-off | operating | 1237.82 | 1.47957 | 0.32544 | 0.322927 | 0.321331 |
| cross | hang-off | extreme | 1485.38 | 1.77549 | 0.390529 | 0.387512 | 0.385597 |
| cross | hang-off | survival | 1856.73 | 2.21936 | 0.488161 | 0.48439 | 0.481996 |
| cross | sag bend | operating | 257.532 | 34.1814 | 0.240792 | 0.236371 | 0.231348 |
| cross | sag bend | extreme | 309.038 | 41.0177 | 0.28895 | 0.283645 | 0.277617 |
| cross | sag bend | survival | 386.298 | 51.2721 | 0.361187 | 0.354556 | 0.347021 |
| cross | touchdown | operating | 257.532 | 34.1814 | 0.240394 | 0.236091 | 0.231176 |
| cross | touchdown | extreme | 309.038 | 41.0177 | 0.288473 | 0.283309 | 0.277411 |
| cross | touchdown | survival | 386.298 | 51.2721 | 0.360591 | 0.354137 | 0.346763 |

Table 9b. Combined utilisation at factored loads, limit 1.0. The results JSON gives the tension, curvature, moment and corrected design factor for every wall.

### slwr-2000m-10in

<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 650 280" role="img">
<title>slwr-2000m-10in zero-offset elevation</title>
<g stroke="currentColor" fill="none">
<path d="M50 35.5 H600 M50 245 H600" stroke-dasharray="4 4"/>
<polyline points="80.0,35.5 82.5,46.9 85.1,58.2 87.8,69.5 90.7,80.8 93.8,92.0 97.1,103.2 100.6,114.3 104.3,125.3 108.4,136.2 112.8,147.0 117.5,157.7 122.7,168.1 128.5,178.2 134.8,187.9 142.0,197.1 150.0,205.6 159.0,213.0 169.0,218.8 180.0,222.7 191.5,224.0 194.5,224.0 197.4,223.7 200.4,223.3 203.3,222.6 206.2,221.9 209.0,220.9 211.8,219.8 214.5,218.6 217.1,217.3 219.7,215.8 222.2,214.2 224.7,212.5 227.1,210.7 229.4,208.8 231.6,206.9 233.8,204.9 235.9,202.8 238.0,200.6 239.9,198.4 241.9,196.1 245.7,191.6 249.7,187.2 253.8,182.8 258.0,178.6 262.4,174.6 266.9,170.7 271.5,166.9 276.3,163.3 281.2,160.0 286.2,156.8 291.4,153.8 296.7,151.1 302.1,148.7 307.6,146.5 313.3,144.6 319.0,143.1 324.9,141.8 330.8,141.0 336.7,140.4 342.6,140.2 349.5,140.5 356.3,141.2 363.0,142.4 369.6,144.0 376.2,146.0 382.6,148.4 388.8,151.2 394.9,154.4 400.8,157.8 406.5,161.6 412.0,165.6 417.4,169.8 422.6,174.3 427.6,179.0 432.4,183.8 437.1,188.8 441.6,193.9 445.9,199.2 450.1,204.6 454.2,210.1 456.2,212.8 458.4,215.5 460.5,218.2 462.8,220.7 465.1,223.2 467.5,225.6 470.0,228.0 472.6,230.2 475.3,232.3 478.1,234.3 480.9,236.2 483.9,237.9 486.9,239.5 490.0,240.9 493.2,242.1 496.5,243.1 499.8,243.9 503.2,244.5 506.6,244.9 510.0,245.0" stroke-width="2.5"/></g>
<g fill="currentColor" font-family="sans-serif" font-size="15">
<text x="600" y="26.5" text-anchor="end">Surface</text>
<text x="600" y="268" text-anchor="end">Seabed at 2000 m depth</text>
<circle cx="80.0" cy="35.5" r="4"/>
<text x="87.0" y="26.5">Hang-off</text>
<circle cx="191.5" cy="224.0" r="4"/>
<text x="159.5" y="197.0">Sag bend</text>
<circle cx="510.0" cy="245.0" r="4"/>
<text x="517.0" y="236.0">Touchdown</text>
</g>
</svg>

Figure 6. [Zero-offset elevation](figures/slwr-2000m-10in.svg) at equal scales. The markers identify the screened locations.

| Location | Offset | Depth (m) | Internal (MPa) | External (MPa) | Burst (1) | Collapse (1) | F_d_corr (1) |
| --- | --- | --- | --- | --- | --- | --- | --- |
| hang-off | all | 0.000 | 20 | 0 | 0.395161 / 0.332206 / 0.27567 | 0 / 0 / 0 | 0.734889 / 0.754565 / 0.769002 |
| sag bend | near | 1821.554 | 35.1838 | 18.3099 | 0.333396 / 0.280281 / 0.232582 | 0.556372 / 0.455398 / 0.375494 | 0.75423 / 0.767934 / 0.778061 |
| touchdown | all | 2000.000 | 36.6713 | 20.1036 | 0.327345 / 0.275194 / 0.228361 | 0.610876 / 0.500011 / 0.412278 | 0.755924 / 0.769111 / 0.778861 |
| sag bend | zero | 1800.000 | 35.0042 | 18.0933 | 0.334127 / 0.280895 / 0.233092 | 0.549788 / 0.45001 / 0.37105 | 0.754022 / 0.767791 / 0.777964 |
| sag bend | far | 1776.765 | 34.8105 | 17.8597 | 0.334915 / 0.281558 / 0.233641 | 0.542692 / 0.444201 / 0.366261 | 0.753799 / 0.767635 / 0.777858 |
| sag bend | cross | 1799.781 | 35.0023 | 18.0911 | 0.334134 / 0.280902 / 0.233097 | 0.549722 / 0.449955 / 0.371005 | 0.75402 / 0.767789 / 0.777963 |

Table 10a. Pressure checks for all three scenarios, limit 1.0. Each triplet gives thinner / base / thicker.

| Offset | Location | Scenario | Base T (kN) | Base M (kN·m) | Thinner (1) | Base (1) | Thicker (1) |
| --- | --- | --- | --- | --- | --- | --- | --- |
| near | hang-off | operating | 2402.18 | 2.40111 | 0.430998 | 0.426002 | 0.423467 |
| near | hang-off | extreme | 2882.62 | 2.88134 | 0.517198 | 0.511203 | 0.50816 |
| near | hang-off | survival | 3603.27 | 3.60167 | 0.646497 | 0.639004 | 0.6352 |
| near | sag bend | operating | 466.258 | 63.7339 | 0.259009 | 0.253768 | 0.249374 |
| near | sag bend | extreme | 559.51 | 76.4807 | 0.310811 | 0.304522 | 0.299248 |
| near | sag bend | survival | 699.387 | 95.6008 | 0.388514 | 0.380653 | 0.374061 |
| near | touchdown | operating | 466.258 | 63.7339 | 0.258429 | 0.25338 | 0.249118 |
| near | touchdown | extreme | 559.51 | 76.4807 | 0.310114 | 0.304056 | 0.298941 |
| near | touchdown | survival | 699.387 | 95.6008 | 0.387643 | 0.38007 | 0.373676 |
| zero | hang-off | operating | 2415.16 | 2.55817 | 0.43374 | 0.428704 | 0.426141 |
| zero | hang-off | extreme | 2898.19 | 3.0698 | 0.520488 | 0.514445 | 0.511369 |
| zero | hang-off | survival | 3622.74 | 3.83726 | 0.65061 | 0.643056 | 0.639212 |
| zero | sag bend | operating | 502.139 | 59.1796 | 0.252474 | 0.247551 | 0.243458 |
| zero | sag bend | extreme | 602.567 | 71.0156 | 0.302968 | 0.297061 | 0.292149 |
| zero | sag bend | survival | 753.208 | 88.7695 | 0.37871 | 0.371326 | 0.365186 |
| zero | touchdown | operating | 502.139 | 59.1796 | 0.251838 | 0.247126 | 0.243177 |
| zero | touchdown | extreme | 602.567 | 71.0156 | 0.302206 | 0.296551 | 0.291812 |
| zero | touchdown | survival | 753.208 | 88.7695 | 0.377758 | 0.370688 | 0.364766 |
| far | hang-off | operating | 2430.33 | 2.72691 | 0.436906 | 0.431821 | 0.42923 |
| far | hang-off | extreme | 2916.4 | 3.27229 | 0.524287 | 0.518185 | 0.515076 |
| far | hang-off | survival | 3645.49 | 4.09037 | 0.655359 | 0.647731 | 0.643845 |
| far | sag bend | operating | 542.006 | 54.8267 | 0.247191 | 0.242567 | 0.238762 |
| far | sag bend | extreme | 650.407 | 65.792 | 0.296629 | 0.291081 | 0.286514 |
| far | sag bend | survival | 813.009 | 82.24 | 0.370786 | 0.363851 | 0.358142 |
| far | touchdown | operating | 542.006 | 54.8267 | 0.246496 | 0.242102 | 0.238454 |
| far | touchdown | extreme | 650.407 | 65.792 | 0.295795 | 0.290522 | 0.286145 |
| far | touchdown | survival | 813.009 | 82.24 | 0.369744 | 0.363153 | 0.357681 |
| cross | hang-off | operating | 2415.29 | 2.55978 | 0.433769 | 0.428731 | 0.426169 |
| cross | hang-off | extreme | 2898.35 | 3.07174 | 0.520523 | 0.514477 | 0.511403 |
| cross | hang-off | survival | 3622.93 | 3.83967 | 0.650654 | 0.643097 | 0.639253 |
| cross | sag bend | operating | 502.509 | 59.136 | 0.252415 | 0.247496 | 0.243406 |
| cross | sag bend | extreme | 603.011 | 70.9632 | 0.302899 | 0.296995 | 0.292087 |
| cross | sag bend | survival | 753.764 | 88.704 | 0.378623 | 0.371243 | 0.365108 |
| cross | touchdown | operating | 502.509 | 59.136 | 0.25178 | 0.24707 | 0.243125 |
| cross | touchdown | extreme | 603.011 | 70.9632 | 0.302136 | 0.296484 | 0.29175 |
| cross | touchdown | survival | 753.764 | 88.704 | 0.37767 | 0.370605 | 0.364687 |

Table 10b. Combined utilisation at factored loads, limit 1.0. The results JSON gives the tension, curvature, moment and corrected design factor for every wall.

### slwr-2500m-12in

<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 650 280" role="img">
<title>slwr-2500m-12in zero-offset elevation</title>
<g stroke="currentColor" fill="none">
<path d="M50 35.5 H600 M50 245 H600" stroke-dasharray="4 4"/>
<polyline points="80.0,35.5 82.5,46.9 85.1,58.2 87.8,69.5 90.7,80.8 93.8,92.0 97.1,103.2 100.6,114.3 104.3,125.3 108.4,136.2 112.8,147.0 117.5,157.7 122.7,168.1 128.5,178.2 134.8,187.9 142.0,197.1 150.0,205.6 159.0,213.0 169.0,218.8 180.0,222.7 191.5,224.0 194.5,224.0 197.4,223.7 200.4,223.3 203.3,222.6 206.2,221.9 209.0,220.9 211.8,219.8 214.5,218.6 217.1,217.3 219.7,215.8 222.2,214.2 224.7,212.5 227.1,210.7 229.4,208.8 231.6,206.9 233.8,204.9 235.9,202.8 238.0,200.6 239.9,198.4 241.9,196.1 245.7,191.6 249.7,187.2 253.8,182.8 258.0,178.6 262.4,174.6 266.9,170.7 271.5,166.9 276.3,163.3 281.2,160.0 286.2,156.8 291.4,153.8 296.7,151.1 302.1,148.7 307.6,146.5 313.3,144.6 319.0,143.1 324.9,141.8 330.8,141.0 336.7,140.4 342.6,140.2 349.5,140.5 356.3,141.2 363.0,142.4 369.6,144.0 376.2,146.0 382.6,148.4 388.8,151.2 394.9,154.4 400.8,157.8 406.5,161.6 412.0,165.6 417.4,169.8 422.6,174.3 427.6,179.0 432.4,183.8 437.1,188.8 441.6,193.9 445.9,199.2 450.1,204.6 454.2,210.1 456.2,212.8 458.4,215.5 460.5,218.2 462.8,220.7 465.1,223.2 467.5,225.6 470.0,228.0 472.6,230.2 475.3,232.3 478.1,234.3 480.9,236.2 483.9,237.9 486.9,239.5 490.0,240.9 493.2,242.1 496.5,243.1 499.8,243.9 503.2,244.5 506.6,244.9 510.0,245.0" stroke-width="2.5"/></g>
<g fill="currentColor" font-family="sans-serif" font-size="15">
<text x="600" y="26.5" text-anchor="end">Surface</text>
<text x="600" y="268" text-anchor="end">Seabed at 2500 m depth</text>
<circle cx="80.0" cy="35.5" r="4"/>
<text x="87.0" y="26.5">Hang-off</text>
<circle cx="191.5" cy="224.0" r="4"/>
<text x="159.5" y="197.0">Sag bend</text>
<circle cx="510.0" cy="245.0" r="4"/>
<text x="517.0" y="236.0">Touchdown</text>
</g>
</svg>

Figure 7. [Zero-offset elevation](figures/slwr-2500m-12in.svg) at equal scales. The markers identify the screened locations.

| Location | Offset | Depth (m) | Internal (MPa) | External (MPa) | Burst (1) | Collapse (1) | F_d_corr (1) |
| --- | --- | --- | --- | --- | --- | --- | --- |
| hang-off | all | 0.000 | 20 | 0 | 0.399577 / 0.332584 / 0.292277 | 0 / 0 / 0 | 0.73336 / 0.754459 / 0.765067 |
| sag bend | near | 2276.942 | 20 | 22.8874 | -0.057687 / -0.0480151 / -0.042196 | 0.705095 / 0.569951 / 0.497696 | 0.798218 / 0.798836 / 0.799112 |
| touchdown | all | 2500.000 | 20 | 25.1295 | -0.102482 / -0.0853001 / -0.0749622 | 0.774169 / 0.625785 / 0.546452 | 0.794361 / 0.79632 / 0.797196 |
| sag bend | zero | 2250.000 | 20 | 22.6166 | -0.0522764 / -0.0435117 / -0.0382383 | 0.696752 / 0.563207 / 0.491807 | 0.798537 / 0.799044 / 0.799271 |
| sag bend | far | 2220.956 | 20 | 22.3246 | -0.0464437 / -0.0386569 / -0.0339719 | 0.687758 / 0.555937 / 0.485459 | 0.798845 / 0.799246 / 0.799425 |
| sag bend | cross | 2249.726 | 20 | 22.6138 | -0.0522214 / -0.0434659 / -0.0381981 | 0.696667 / 0.563138 / 0.491747 | 0.79854 / 0.799046 / 0.799273 |

Table 11a. Pressure checks for all three scenarios, limit 1.0. Each triplet gives thinner / base / thicker.

| Offset | Location | Scenario | Base T (kN) | Base M (kN·m) | Thinner (1) | Base (1) | Thicker (1) |
| --- | --- | --- | --- | --- | --- | --- | --- |
| near | hang-off | operating | 2840.49 | 3.7981 | 0.318994 | 0.359202 | 0.383272 |
| near | hang-off | extreme | 3408.59 | 4.55772 | 0.382793 | 0.431042 | 0.459927 |
| near | hang-off | survival | 4260.73 | 5.69715 | 0.478492 | 0.538803 | 0.574909 |
| near | sag bend | operating | 551.333 | 100.815 | 0.216121 | 0.223221 | 0.227196 |
| near | sag bend | extreme | 661.6 | 120.978 | 0.259345 | 0.267866 | 0.272636 |
| near | sag bend | survival | 827 | 151.222 | 0.324181 | 0.334832 | 0.340795 |
| near | touchdown | operating | 551.333 | 100.815 | 0.21717 | 0.223927 | 0.227743 |
| near | touchdown | extreme | 661.6 | 120.978 | 0.260604 | 0.268712 | 0.273291 |
| near | touchdown | survival | 827 | 151.222 | 0.325755 | 0.33589 | 0.341614 |
| zero | hang-off | operating | 2855.83 | 4.04656 | 0.321112 | 0.361521 | 0.385713 |
| zero | hang-off | extreme | 3427 | 4.85587 | 0.385334 | 0.433825 | 0.462856 |
| zero | hang-off | survival | 4283.74 | 6.06984 | 0.481668 | 0.542282 | 0.57857 |
| zero | sag bend | operating | 593.761 | 93.6109 | 0.208862 | 0.216815 | 0.221318 |
| zero | sag bend | extreme | 712.513 | 112.333 | 0.250635 | 0.260178 | 0.265581 |
| zero | sag bend | survival | 890.641 | 140.416 | 0.313294 | 0.325222 | 0.331976 |
| zero | touchdown | operating | 593.761 | 93.6109 | 0.20996 | 0.217557 | 0.221894 |
| zero | touchdown | extreme | 712.513 | 112.333 | 0.251952 | 0.261068 | 0.266273 |
| zero | touchdown | survival | 890.641 | 140.416 | 0.31494 | 0.326335 | 0.332841 |
| far | hang-off | operating | 2873.78 | 4.31344 | 0.323548 | 0.364196 | 0.388529 |
| far | hang-off | extreme | 3448.54 | 5.17613 | 0.388258 | 0.437035 | 0.466235 |
| far | hang-off | survival | 4310.67 | 6.47017 | 0.485322 | 0.546293 | 0.582794 |
| far | sag bend | operating | 640.903 | 86.7251 | 0.202594 | 0.211466 | 0.216537 |
| far | sag bend | extreme | 769.084 | 104.07 | 0.243113 | 0.253759 | 0.259845 |
| far | sag bend | survival | 961.355 | 130.088 | 0.303892 | 0.317199 | 0.324806 |
| far | touchdown | operating | 640.903 | 86.7251 | 0.203738 | 0.212243 | 0.217143 |
| far | touchdown | extreme | 769.084 | 104.07 | 0.244486 | 0.254691 | 0.260571 |
| far | touchdown | survival | 961.355 | 130.088 | 0.305607 | 0.318364 | 0.325714 |
| cross | hang-off | operating | 2856 | 4.04906 | 0.321134 | 0.361546 | 0.385739 |
| cross | hang-off | extreme | 3427.2 | 4.85887 | 0.385361 | 0.433856 | 0.462887 |
| cross | hang-off | survival | 4284 | 6.07359 | 0.481701 | 0.54232 | 0.578609 |
| cross | sag bend | operating | 594.199 | 93.5418 | 0.208796 | 0.216757 | 0.221265 |
| cross | sag bend | extreme | 713.039 | 112.25 | 0.250555 | 0.260109 | 0.265518 |
| cross | sag bend | survival | 891.298 | 140.313 | 0.313194 | 0.325136 | 0.331898 |
| cross | touchdown | operating | 594.199 | 93.5418 | 0.209894 | 0.217499 | 0.221842 |
| cross | touchdown | extreme | 713.039 | 112.25 | 0.251873 | 0.260999 | 0.26621 |
| cross | touchdown | survival | 891.298 | 140.313 | 0.314842 | 0.326249 | 0.332763 |

Table 11b. Combined utilisation at factored loads, limit 1.0. The results JSON gives the tension, curvature, moment and corrected design factor for every wall.

## Independent comparison

The hand calculation uses the equations in Table 5. With p_net = p_i − p_e, the checks are

- Thin-wall burst uses p_b = 0.45 (SMYS + SMTS) ln(OD/ID) and utilisation p_net / (f_d p_b).
- Collapse uses p_el = 2E(t/OD)³ / (1 − ν²), p_y = 2 SMYS t / OD and utilisation p_e / (f_c p_c).
- Linear interaction uses (|T|/T_y + |M|/M_y) / F_d_corr. The pressure correction uses burst resistance
  for net internal pressure and collapse resistance for net external pressure. Utilisation is unbounded
  above the pressure limit or at the limit with positive mechanical demand.

Across 540 rows the maximum relative difference is 4.66e-16
against the assumed tolerance of 1e-09, using absolute difference at zero.
The status is **pass**. Each JSON row retains the largest difference across its checks.
Agreement outside tolerance leaves the result not established because independent numerical confirmation is missing.
The tests reconstruct the section loads, pressures and checks from the static results using only `math` for the arithmetic.

## Scope and missing evidence

- Worked TTR results are absent. This screen covers the SCR and SLWR configurations only.
- DNV-ST-F201 is not implemented in this engine as a full three-check screen. The separate
  [DNV-ST-F201 strategy](../../../../src/digitalmodel/structural/analysis/wall_thickness_codes/dnv_st_f201.py#L128)
  implements pressure containment and combined loading without a standalone collapse check. See [#878](https://github.com/vamseeachanta/digitalmodel/issues/878).
- The generic static inputs omit joint stiffness, waves, currents and vessel motions. Joint moments, dynamic response,
  fatigue and vortex-induced vibration are not established.
- Agreement with the repository equations establishes arithmetic consistency. Compliance with a particular edition
  of API STD 2RD is not established because the strategy lacks edition-specific citations for its factors.

## Reproduce

Run from the repository root with the repository test dependencies available. The calculation uses Python only.

```bash
PYTHONPATH=src uv run python scripts/riser_capability/build_riser_code_check_worked_configurations.py
PYTHONPATH=src uv run python scripts/riser_capability/build_riser_code_check_worked_configurations.py --check
PYTHONPATH=src uv run python -m pytest tests/riser_capability/test_riser_code_check_worked_configurations.py -q
```

The [shared inputs](../../../../examples/workflows/riser-worked-configurations/code-check-scr-slwr.yml) and [static results](scr-slwr-results.json)
produce the [full results](code-check-scr-slwr-results.json).

## Run-it-yourself prompt

> Rebuild the worked SCR and SLWR screen with the commands above. Check the governing row for each wall by hand. Change the assumed survival multiplier in a local copy, regenerate and compare the governing checks and percentage changes. Identify any missing evidence. Use only generic data.
