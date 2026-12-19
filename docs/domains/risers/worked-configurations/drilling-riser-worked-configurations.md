# Marine drilling riser worked configuration: 762 m static tier

## Summary

Generic bare-pipe drilling riser in 762 m water depth, issue 3944 first slice. The 1524 m and 3048 m cases, separate SVG files and variable-section assemblies remain open. Static response uses `riser_response.solve_static_response`; tension uses `stackup`; periods use `global_model.hand_checks`. No licensed solver and no project data are used. Each result below is bound to a criterion and a comparator and is a static screening value only.

## Inputs and basis

Section files (each read; all three hold `Nominal_OD: 21` and `Design_WT : 0.875` under `Outer_Pipe.Geometry`): `config/pipe/pipe_py_21OD_0875in_2500ft_upper_riser.yml`, `config/pipe/pipe_py_21OD_0875in_2500ft_mid_riser.yml`, `config/pipe/pipe_py_21OD_0875in_2500ft_lower_riser.yml`. Inch to metre: 0.0254 m exactly, NIST SP 811 (2008 edition), Appendix B.9.

| Input | Value | Unit | Status | Source |
|---|---|---|---|---|
| water_depth_m | 762.0 | m | assumed | generic depth; 2500 ft of the section_files names times 0.3048 m/ft (NIST SP 811, 2008 edition, Appendix B.9) |
| length_m | 762.0 | m | assumed | flex-joint to flex-joint length taken equal to water depth; stack height and air gap omitted |
| youngs_modulus_pa | 207000000000.0 | Pa | assumed | generic carbon steel modulus; the section files name the grade only |
| steel_density_kg_m3 | 7850.0 | kg/m3 | assumed | generic carbon steel |
| seawater_density_kg_m3 | 1025.0 | kg/m3 | assumed | generic seawater |
| mud_density_kg_m3 | 1440.0 | kg/m3 | assumed | generic drilling fluid, about 12.0 lb/gal |
| gravity_m_s2 | 9.80665 | m/s2 | cited | NIST standard acceleration of gravity, as in global_model/hand_checks.py G |
| f_wt | 1.05 | 1 | cited | drilling_riser/stackup.py F_WT_DEFAULT; ABS Guidance Notes on Drilling Riser Analysis (2017), Section 3, Subsection 3, item iii), Eq. (3.2) |
| f_bt | 0.96 | 1 | cited | drilling_riser/stackup.py F_BT_DEFAULT; ABS Guidance Notes on Drilling Riser Analysis (2017), Section 3, Subsection 3, item iii), Eq. (3.2) |
| buoyancy_uplift_n | 0.0 | N | assumed | bare pipe; no buoyancy modules |
| base_tension_ratio | 1.3 | 1 | assumed | applied top tension over minimum slip-ring tension; not a code value |
| sensitivity_tension_ratios | 1.1, 1.25, 1.5 | 1 | assumed | issue 3944 sensitivity steps |
| offset_fractions | 0.01, 0.02, 0.04 | 1 | assumed | issue 3944 offsets, fraction of water depth |
| current_speed_m_s | 0.5 | m/s | assumed | generic uniform current, collinear with offset |
| drag_coefficient | 1.2 | 1 | assumed | generic bare-pipe normal drag coefficient |
| added_mass_coefficient | 1.0 | 1 | assumed | generic circular-section normal added mass coefficient |
| flexjoint_mean_limit_deg | 2.0 | deg | assumed | API RP 16Q method basis; riser_database/getters.py holds 2.0 deg citing the 1993 edition, but the crosswalk row is public-metadata-required-before-citation-use |
| flexjoint_max_limit_deg | 4.0 | deg | assumed | API RP 16Q method basis; riser_database/getters.py holds 4.0 deg citing the 1993 edition, but the crosswalk row is public-metadata-required-before-citation-use |
| period_relative_tolerance | 0.05 | 1 | assumed | agreement tolerance for string-dominated modes |
| string_dominated_limit | 0.1 | 1 | assumed | bending parameter EI*(n*pi/L)^2/T_bottom below which a mode is string-dominated |

Table 1. Case inputs with unit, status and source.

| Property | Value |
|---|---|
| Outer diameter | 21.000 in (533.400 mm), cited section files |
| Wall thickness | 0.875 in (22.225 mm), cited section files |
| Bending stiffness EI | 2.418e+08 N.m2 (`global_model.spec.tube_section`) |
| Steel area / bore area | 0.03569 m2 / 0.18777 m2 |
| Mass per metre incl. mud and added mass | 779.6 kg/m |

Table 2. Section properties from the cited 21 in joint files; bare pipe, no buoyancy.

## Tension budget

| Quantity | Value (kN) | Basis |
|---|---|---|
| Flooded steel apparent weight Ws | 1820.3 | A_steel (rho_s - rho_w) g L |
| Apparent weight with mud head | 2402.6 | `minimum_slip_ring_tension` with f_wt = f_bt = 1 |
| Minimum slip-ring tension T_SRmin | 2493.6 | `minimum_slip_ring_tension`, ABS Guidance Notes on Drilling Riser Analysis (2017), Section 3, Subsection 3, item iii), Eq. (3.2) |
| Applied top tension (ratio 1.3, assumed) | 3241.7 | `top_tension_required(T_SRmin, dynamic_factor=1.3)` |
| Effective tension, top to bottom | 3241.7 / 2641.0 / 2040.4 / 1439.7 / 839.1 | `effective_tension` at 0, 0.25, 0.5, 0.75, 1 L |

Table 3. Tension budget. Criterion: applied top tension >= T_SRmin, margin 748.1 kN; criterion effective tension > 0 along the string: pass. Fluid head is counted once, through Ai (dm Hm - dw Hw).

## Static response

Uniform current load w = 0.5 rho Cd D U^2 = 0.5 x 1025.0 x 1.2 x 0.5334 x 0.5^2 = 82.01 N/m (rho, Cd and U assumed; D cited), collinear with the vessel offset. The constant tension of the beam-column is the mid-length effective tension, 2040.4 kN (screening simplification; Table 4a gives the varying-tension values). Flex-joint angle criteria name API RP 16Q as the method basis; the limit values are inputs marked assumed (Table 1). The maximum-limit check covers the static angle only.

| Offset | Lower angle (deg) | Closed form (deg) | Upper angle (deg) | Max moment (kN.m) | Comparator | Mean limit 2.0 deg (margin) | Max limit 4.0 deg (margin) |
|---|---|---|---|---|---|---|---|
| 1 % (7.62 m) | 1.425 | 1.425 | -0.279 | 9.72 | pass | pass (+0.575) | pass (+2.575) |
| 2 % (15.24 m) | 1.998 | 1.998 | 0.294 | 9.72 | pass | pass (+0.002) | pass (+2.002) |
| 4 % (30.48 m) | 3.144 | 3.144 | 1.439 | 9.72 | pass | violation (-1.144) | pass (+0.856) |

Table 4. Static response at ratio 1.3. Comparator: closed form in the builder docstring, relative tolerance 1e-09. The 2 % margin is small and depends on the assumed current.

Tension varying along the riser (#4860). The effective tension falls linearly from 3241.7 kN at the top to 839.1 kN at the lower flex joint (Table 3). The constant mid-length tension of Table 4 understates the lower flex-joint angle; Table 4a gives the same cases with the varying tension (`solve_static_response(..., bottom_tension_n=...)`). The taut-string value is the hand comparator; the beam value lies below it by the pinned-end bending layer.

| Offset | Lower angle, constant T (deg) | Lower angle, varying T (deg) | Taut string (deg) | Upper angle, varying T (deg) | Max moment, varying T (kN.m) | Mean limit 2.0 deg (margin) | Max limit 4.0 deg (margin) |
|---|---|---|---|---|---|---|---|
| 1 % (7.62 m) | 1.425 | 2.638 | 2.881 | -0.348 | 47.24 | violation (-0.638) | pass (+1.362) |
| 2 % (15.24 m) | 1.998 | 3.785 | 4.095 | -0.031 | 60.36 | violation (-1.785) | pass (+0.215) |
| 4 % (30.48 m) | 3.144 | 6.078 | 6.522 | 0.603 | 86.60 | violation (-4.078) | violation (-2.078) |

Table 4a. Static response at ratio 1.3 with effective tension varying linearly from top to bottom. Taut string: T y' = C - w z with C = [X + w (L/q - Tb ln(Tt/Tb)/q^2)] q / ln(Tt/Tb), lower angle C/Tb.

Closed-form limits at the base tension: pure offset 30.48 m gives lower and upper angles 0.040000 and 0.040000 rad against rigid tilt X/L = 0.040000 rad and maximum moment 0 N.m against zero; pure current gives 0.014876 rad against the closed form 0.014876 rad and the string limit wL/(2T) = 0.015314 rad.

<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 420 500" width="420" height="500">
<g fill="none" stroke="currentColor" font-family="sans-serif" font-size="12">
<line x1="60" y1="40" x2="60" y2="440" stroke-dasharray="2 4"/>
<polyline points="60.0,440.0 64.7,400.0 68.9,360.0 72.4,320.0 75.3,280.0 77.6,240.0 79.3,200.0 80.4,160.0 80.9,120.0 80.7,80.0 80.0,40.0" stroke-dasharray="" stroke-width="2"/>
<line x1="260" y1="70" x2="290" y2="70" stroke-dasharray="" stroke-width="2"/>
<text x="296" y="74" fill="currentColor" stroke="none">1 % offset</text>
<polyline points="60.0,440.0 66.7,400.0 72.9,360.0 78.4,320.0 83.3,280.0 87.6,240.0 91.3,200.0 94.4,160.0 96.9,120.0 98.7,80.0 100.0,40.0" stroke-dasharray="8 4" stroke-width="2"/>
<line x1="260" y1="86" x2="290" y2="86" stroke-dasharray="8 4" stroke-width="2"/>
<text x="296" y="90" fill="currentColor" stroke="none">2 % offset</text>
<polyline points="60.0,440.0 70.7,400.0 80.9,360.0 90.4,320.0 99.3,280.0 107.6,240.0 115.3,200.0 122.4,160.0 128.9,120.0 134.7,80.0 140.0,40.0" stroke-dasharray="2 2" stroke-width="2"/>
<line x1="260" y1="102" x2="290" y2="102" stroke-dasharray="2 2" stroke-width="2"/>
<text x="296" y="106" fill="currentColor" stroke="none">4 % offset</text>
<text x="10" y="30" fill="currentColor" stroke="none">Tension ring / upper flex joint</text>
<text x="10" y="460" fill="currentColor" stroke="none">Lower flex joint / wellhead</text>
<text x="10" y="485" fill="currentColor" stroke="none">Lateral scale 5 times the vertical scale (762 m drawn as 400 px)</text>
</g>
</svg>

Figure 1. Elevation from tension ring to wellhead at ratio 1.3 with current; the dotted line is the undeflected axis; lateral scale exaggerated 5 times.

## Lateral natural periods

| Mode | Tensioned beam (s) | WKB string (s) | EI(n pi/L)^2/T_bottom | Difference (%) | Status |
|---|---|---|---|---|---|
| 1 | 31.438 | 31.329 | 0.0049 | -0.35 | agree |
| 2 | 15.581 | 15.664 | 0.0196 | +0.54 | agree |
| 3 | 10.301 | 10.443 | 0.0441 | +1.38 | agree |
| 4 | 7.646 | 7.832 | 0.0784 | +2.43 | agree |
| 5 | 6.042 | 6.266 | 0.1224 | +3.70 | not compared: bending-influenced mode |

Table 5. Two methods as mutual comparators: `tensioned_beam_periods` (254 pinned-pinned elements, linear effective tension, structure, mud and added mass) and `wkb_string_periods`. Tolerance 5 % (assumed) for string-dominated modes (bending parameter <= 0.1); other modes are reported, not compared.

## Top-tension sensitivity

| Ratio to T_SRmin | Top tension (kN) | Offset | Lower angle (deg) | Change against ratio 1.3 (%) |
|---|---|---|---|---|
| 1.1 | 2742.9 | 1 % | 1.696 | +19.00 |
| 1.1 | 2742.9 | 2 % | 2.269 | +13.55 |
| 1.1 | 2742.9 | 4 % | 3.415 | +8.61 |
| 1.25 | 3117.0 | 1 % | 1.480 | +3.83 |
| 1.25 | 3117.0 | 2 % | 2.053 | +2.73 |
| 1.25 | 3117.0 | 4 % | 3.199 | +1.74 |
| 1.5 | 3740.4 | 1 % | 1.260 | -11.60 |
| 1.5 | 3740.4 | 2 % | 1.833 | -8.27 |
| 1.5 | 3740.4 | 4 % | 2.979 | -5.26 |

Table 6. Lower flex-joint angle sensitivity; only the current term depends on tension, so offset tilt is unchanged.

## What is not established

- Dynamic response, riser recoil, hang-off and VIV are not established by this static tier; wave and vessel motion histories, a qualified dynamic model, disconnect sequences and current profiles with modal response are absent. The solver tier is the generic drilling riser campaign under `docs/domains/orcaflex/library/campaigns/generic-drilling-riser/`; that campaign concerns a separate 1020 m template and is not evidence for this case.
- API RP 16Q flex-joint limit values are not established from a held edition; the repository crosswalk revision field for API RP 16Q reads `public-metadata-required-before-citation-use`.
- Stress, stack and conductor loads, buoyancy modules, variable sections and the 1524 m and 3048 m cases are not established in this slice.

## Reproduce appendix

```bash
PYTHONPATH=src uv run --no-sync python scripts/riser_capability/build_drilling_riser_worked_configurations.py
PYTHONPATH=src uv run --no-sync python scripts/riser_capability/build_drilling_riser_worked_configurations.py --check
PYTHONPATH=src uv run --no-sync python -m pytest tests/riser_capability/test_drilling_riser_worked_configurations.py -q
uv run --no-sync python scripts/enforcement/check-engineering-register.py docs/domains/risers/worked-configurations/drilling-riser-worked-configurations.md
```

## Run-it-yourself prompt

> In this repository, read the engineering register and the drilling riser worked-configuration builder. Rerun the builder, its --check mode, its tests and the register check with the commands above. Change one assumed input in `examples/workflows/riser-worked-configurations/drilling-762m.yml`, regenerate, and report each criterion with its limit, computed value and comparator. Use no project data, network, commits or pushes.
