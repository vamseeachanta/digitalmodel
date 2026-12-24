# Combined environmental loads on unit members

<!-- generated:answer -->
Do not add separate maximum loads when waves act with a current. In this synthetic case the simple sum gives 59.2 kN shear and 3.06 MN m seabed moment. Calculated together, the loads reach 80.4 kN and 4.31 MN m, so the simple sum is 26% and 29% too low. Drag follows the square of the combined velocity, and the simple sum leaves out the product of current and wave velocity. This is a load comparison, not a capacity check.
<!-- /generated:answer -->

Synthetic reference study, revision 1, 21 December 2026. This is a load
comparison under issue #5003, not a return-period storm or a code design check.

## Basis and method

The member is vertical, diameter 1 m, in 100 m water depth. Wind acts on
1 m2 centred 10 m above still water level. All three actions point along
the same horizontal axis. Wind is a synthetic steady 60 s mean of 30 m/s
at the area centre; no gust conversion is applied. Water density is
1025 kg/m3, air density 1.225 kg/m3, Cd = Cm = Cf = 1. These are normalization
inputs, not code-selected coefficients. The regular wave has H = 2 m and
absolute T = 16 s, g = 9.80665 m/s2; current is a uniform 1 m/s. These independently selected
inputs do not establish joint probability, a measured event or a regional storm.

`wind.loads.wind_force`, `current_loads.loads.member_load` and
`wave_loads.loads.morison_member_load` supply the loads. No second force
engine is used. The existing Airy method integrates to still water level
with `stretching="none"`. Both periods pass its registered linear-theory
screen, whose chart boundaries remain to verify. The existing apparent-period
solver includes Doppler shift when current is present; acceleration is
converted back to the fixed frame by T_app/T. Current stretching has no
effect on a slab; no load above still water level is included in this study.
This isolates the interaction and enables closed-form checks. It is not
the wave engine's default moving-surface calculation.

The engine integrates Morison drag on `abs(u_wave + U_current) *
(u_wave + U_current)` and local wave inertia. Steady wind force and its
seabed moment enter each phase before finding maxima. A 720-phase search
with bounded refinement and 64-point depth quadrature finds absolute shear
and moment peaks separately. Their phases can differ; the two maxima are
not a simultaneous force-moment design pair. Steady-only phases in the table
are zero by convention.

## Flow profiles against a slab

All profiles use the same **surface speed**, 1 m/s, D = Cd = 1 and rho =
1025 kg/m3. River water density is intentionally held at this normalization
value; multiply by the actual density divided by 1025 for a project.
They do not have equal depth-averaged speeds or equal discharge. Depth s
increases downward; h = d - s is height above the bed.

- Slab: U = U_s throughout the depth.
- River: synthetic open-channel power law U = U_s (h/d)^(1/6). Its exponent
  and applicability to a real river are not established; bed and measured
  profile evidence are missing.
- Tidal: U = U_s (h/d)^(1/7), from the current register, still to verify.
- Wind-generated: linear decay to zero at 50 m, then zero. The implementation
  uses a tabulated piecewise-linear profile and clips the domain at the bed.
- Loop: synthetic surface-intensified piecewise-linear table below. No
  universal or regional loop-current profile is established by these points.

| Depth s/d | Loop U/U_s | Wind U/U_s at d = 100 m |
| --- | --- | --- |
| 0 | 1 | 1 |
| 0.1 | 0.9 | 0.8 |
| 0.3 | 0.6 | 0.4 |
| 0.5 | 0.333333 | 0 |
| 0.6 | 0.2 | 0 |
| 1 | 0 | 0 |

Table 1. Loop knots are 0, 0.1, 0.3, 0.6, 1; the 0.5 row is interpolated.
Wind knots are 0, 0.5, 1 for this depth. Interpolation is linear in speed,
not in drag. These are alternatives, not components to add together.

<!-- generated:profiles -->
| profile | force_N | moment_Nm | force_over_slab | moment_over_slab |
| --- | --- | --- | --- | --- |
| slab | 51250.000 | 2562500.000 | 1.000 | 1.000 |
| river | 38437.500 | 2196428.571 | 0.750 | 0.857 |
| tidal | 39861.111 | 2242187.500 | 0.778 | 0.875 |
| wind-generated | 8541.667 | 747395.833 | 0.167 | 0.292 |
| loop | 13410.417 | 1082784.375 | 0.262 | 0.423 |
<!-- /generated:profiles -->

Table 2. Full-column force and seabed moment; common surface-speed reference.
[Lookup CSV](flow-unit-lookup.csv) covers 50, 100, 200 m depths and
0.5, 1, 2 m/s surface speeds. Multiply by actual Cd times D and density/1025;
speed scaling is quadratic at fixed profile shape and depth. Moment does not
scale linearly with depth when the wind shear layer remains fixed at 50 m.

![Profile force and moment ratios](flow-comparison.svg)

Figure 1. Solid and open bars are distinguished in black and white. Table 2
is the complete table view.

<!-- generated:sources -->
| profile | source |
| --- | --- |
| slab | uniform reference; analyst definition |
| river | not established; synthetic open-channel power exponent 1/6 |
| tidal | DNV-RP-C205 Environmental conditions and environmental loads (October 2010 (later editions renumber Sections 4 and 6)), Sec. 4.1.4.1, p. 44, tidal current profile v(z) = v(0) ((d+z)/d)^alpha; alpha typically 1/7 in the list of symbols, p. 45 [confirmed] |
| wind-generated | DNV-RP-C205 Environmental conditions and environmental loads (October 2010 (later editions renumber Sections 4 and 6)), Sec. 4.1.4.2-4.1.4.3, p. 44, wind-generated current v(z) = v(0) (d0+z)/d0 for -d0 <= z <= 0; d0 = 50 m in the list of symbols, p. 45 [confirmed] |
| loop | not established; synthetic surface-intensified table, not a regional design profile |
<!-- /generated:sources -->

Table 3. Profile source evidence. A register locator marked to verify is
not confirmed code evidence. The synthetic shapes need project measurements.

## Combined storm results

<!-- generated:storm -->
| case | simple_force_N | peak_force_N | force_bias_percent | simple_moment_Nm | peak_moment_Nm | moment_bias_percent | force_phase_rad | moment_phase_rad |
| --- | --- | --- | --- | --- | --- | --- | --- | --- |
| wind | 551.250 | 551.250 | 0.000 | 60637.500 | 60637.500 | 0.000 | 0.000 | 0.000 |
| wave | 7369.361 | 7369.361 | 0.000 | 436395.347 | 436395.347 | 0.000 | 1.571 | 1.571 |
| current | 51250.000 | 51250.000 | 0.000 | 2562500.000 | 2562500.000 | 0.000 | 0.000 | 0.000 |
| wind + wave | 7920.611 | 7920.611 | 0.000 | 497032.847 | 497032.847 | 0.000 | 1.571 | 1.571 |
| wind + current | 51801.250 | 51801.250 | 0.000 | 2623137.500 | 2623137.500 | 0.000 | 0.000 | 0.000 |
| wave + current | 58619.361 | 79841.130 | -26.580 | 2998895.347 | 4254189.276 | -29.507 | 0.241 | 0.235 |
| wind + wave + current | 59170.611 | 80392.380 | -26.398 | 3059532.847 | 4314826.776 | -29.093 | 0.241 | 0.235 |
<!-- /generated:storm -->

Table 4. N, N m and radians. Bias = 100 (simple / phase-resolved - 1);
negative means the separate-maxima sum understates the phase-resolved value.
[Full precision CSV](combined-unit-lookup.csv). The wave-only comparator
uses the absolute period without current; the combined wave uses its
Doppler-shifted apparent period.

![Separate maxima and phase-resolved shear](combined-comparison.svg)

Figure 2. Solid is the simple sum, open is the phase-resolved shear. Table 4
is the table view and also reports moment and peak phases.

Wind plus current adds exactly because both are steady. Wind plus wave
also reaches the sum for this aligned steady-wind case. Wave plus current
does not: drag acts on the combined velocity, producing the positive
cross term 2 U_current u_wave near the crest. The separate-current and
separate-wave force sum omits it. Inertia peaks away from the crest and
Doppler shift also changes the kinematics. Summing independent load maxima
therefore is not an upper bound on the interacting system. This comparison
does not demonstrate the effect of out-of-phase gusts, directional storms,
irregular waves, structural resonance or dynamic amplification.

## Code combination evidence

The table reports only evidence held in the existing registers. No joint
return-period or three-action load-factor rule is inferred from a wind
averaging period. Clauses marked to verify remain **not established** as
verified requirements. ISO wind and hydrodynamic edition evidence differ.

| Code and edition | Wind averaging evidence | Wave and current together; stretching | Three-action selection |
| --- | --- | --- | --- |
| DNV-RP-C205, October 2010 | Global 60 s; 2.1.1 p14 and 5.1 p47, wind key `mooring.dnv.period` | Vector velocity sum, Doppler and stretching to wave surface; wave key `dnv.current.combination`, 3.3 and 6.2, to verify | not established; joint condition and design-combination clause not held |
| API RP 2A-WSD, 21st edition with Errata and Supplements | Member 3 s; 2.3.2.b.3 p19, wind key `loads.api.gust_period`; not a global combination period | Velocity sum 2.3.1b(6)-(7); linear stretching 2.3.1b(4); wave keys `api2a.current.combination` and `.stretching`, to verify | not established; joint wind-wave-current rule not held |
| ISO 19901-1, 2005 wind evidence; ISO 19902 hydrodynamic edition not established | Local 3 s, global 60 or 3600 s; 7.2 p18 and A.7.2 p37, wind key `mooring.iso.period` | Apparent period, blockage, stretched current; wave key `iso19902.current.rule`, 9.5, to verify; exact edition and subclauses not established | not established; verified joint-condition clause missing |
| API RP 2SK, 3rd edition 2005 | Method 1 steady 60 s; Method 2 hour mean plus spectrum; 3.3 p15 and Appendix B, section B.2.1 p59, wind keys `mooring.api2sk.period` and `spectrum.npd.constants` | Site-specific current profile, current key `api2sk.profile.rule`, Sec. 4 to verify; wave selection and stretching not established | not established; joint environmental selection clause missing |
| BS 6349-1, 2000 | 3 s precursor with 0.85 speed factor to one-minute basis; 34 p79 (July 2000 print), wind key `mooring.bs.factor` | not established; wave-current clauses not held | not established |
| PIANC WG 153B, 2022 | 30 to 60 s; 7.3 p7-152, wind key `mooring.pianc.period` | not established; wave-current clauses not held | not established |
| OCIMF MEG4, 2018 | 30 s; 3.2.2 p49-50 and 9.3.4.1 p208, wind key `mooring.meg4.period` | not established; wave-current clauses not held | not established |
| UFC 4-159-03, 2016 change | 30 s conversion basis; Figure 3-5, wind key `mooring.ufc.ratios` | not established; wave-current clauses not held | not established |

Table 5. Value and locator summary, without standard text. Sources:
[wind register](../../../../src/digitalmodel/wind/data/wind_basis_register.yml),
[current register](../../../../src/digitalmodel/current_loads/data/current_basis_register.yml),
[wave register](../../../../src/digitalmodel/wave_loads/data/wave_basis_register.yml).
The existing [wind basis study](../wind/mooring-wind-basis.md) gives the
period-conversion comparisons. No period conversion is performed here.

This choice is not registered as a new `digitalmodel.code_sensitivity`
comparison: the seven rows change physics included under one synthetic
basis, not code or edition. The evidence does not support multiple complete
code combination implementations with comparable outputs. Existing wind,
current and wave code comparisons retain their own source status.

## How a project uses it

Keep one input file in the project repository, following
[the synthetic input](../../../../examples/wave/combined-storm.json).
Run one command from the repository root:

```sh
python -m digitalmodel.wave_loads.combined_report --input examples/wave/combined-storm.json
```

The command prints the module version and seven combinations. Cite this
page, revision 1, together with the printed digitalmodel version as one
calculation citation. Input lengths are m, speeds m/s and period s; cd and
cm are dimensionless. The diameter and wind area remain unit values.
The command rejects waves outside the existing linear-theory screen.
Use measured flow and jointly specified storm conditions for a project;
this wrapper accepts uniform storm current only. The profile lookup is a
separate comparison, not a claim that these synthetic profiles represent
the storm. Three-action code compliance remains not established.

Regenerate the fixed public artifacts with
`python -m digitalmodel.wave_loads.combined_report --write`.
Wind scales with Cf A; current drag with Cd D; wave inertia with Cm D^2.
For changes of diameter or coefficients, recompute peaks with the existing
engine rather than scaling the total peak by one factor.

## Verification and limits

Independent tests integrate slab and power-law drag analytically:
F = K U_s^2 d/(2 alpha + 1), M = K U_s^2 d^2/(2 alpha + 2),
where K = rho Cd D/2 and slab alpha = 0. Airy plus uniform-current
checks integrate the cosh velocity shape and its square in closed form,
including moment and a separately solved dispersion root. A dense independent
phase scan checks one total including wind. Refining depth and phase counts
checks numerical convergence; it does not establish physical validation.

No measured-event comparison, worked project validation, licensed solver
benchmark, resistance check, regulator-specific acceptance, current reversal,
directional spreading, wave breaking, diffraction or dynamic response is
established. Cd and Cm need project Reynolds, KC and roughness justification.

## Continual improvement

1. Confirm the registered wave-current clauses against the governing editions,
   including joint wind-wave-current conditions and factors.
2. Replace synthetic river and loop tables with public measured profiles,
   uncertainty bounds and project-specific density.
3. Add directional and fluctuating wind cases and test peak phase convergence.
4. Compare moving-surface and nonlinear wave results, then validate against a
   measured event or independently reviewed project calculation.
