# Solver-neutral case spec

`digitalmodel.parametrics.case_spec` defines one case spec for every solver and expands a base spec into a parametric matrix (#7287).

## Sections

| Key | Type | Content |
| --- | --- | --- |
| `case_id` | string | Letters, digits, `.`, `_`, `-`; expanded cases append a 10-character hash of their parameters |
| `basis` | object | `status` (`cited`, `synthetic` or `project`) and `statement` of where the values come from |
| `structure` | object | Structure type and its geometry |
| `line_types` | list of objects | Pipe, chain, wire or cable properties |
| `environment` | object | Water depth, waves, current and wind |
| `soil` | object | Soil type and strength profile |
| `load_case` | object | Name and type of the load case |
| `analysis` | object | Solver and analysis settings |
| `parameters` | object | Set by the expanders: the values varied in this case |

Table 1. Case spec sections; the schema is `CASE_SPEC_SCHEMA`. It fixes the sections, not their contents.

## Expanders

- `full_factorial(base, axes)` gives every combination of the values at dotted paths, for example `environment.wave.hs_m` or `line_types.0.outer_diameter_m`. The last axis varies fastest. A path must already exist in the base spec. `case_id`, `basis` and `parameters` cannot be varied. Each value must be a finite real number, text that is not blank, padded or numeric, or a list or mapping of these. NumPy scalars, for example from `list(np.arange(...))`, are set as Python `int` or `float`, so the case hashes and writes to YAML as the plain value would. Booleans, None, NaN, infinities, complex numbers, dates, times and masked entries are refused with the axis named. A list index is written in ASCII digits without a leading zero.
- `latin_hypercube(base, ranges, n_samples=..., seed=...)` puts one sample in each of `n_samples` equal strata of every uniform range (McKay, Beckman and Conover (1979), Technometrics 21(2), 239-245). The same seed gives the same cases.
- `correlated_latin_hypercube(base, ranges, correlation=..., n_samples=..., seed=...)` gives the same strata and reorders each column so the ranges carry a target rank correlation (Iman and Conover (1982), Communications in Statistics - Simulation and Computation 11(3), 311-334; the code uses van der Waerden scores, and that this is the paper's score choice is assumed, not checked against the publisher's text). The matrix has one row per range in range order. It must be symmetric and positive definite, with a unit diagonal. The cases record it in `parameters.correlation`.
- `joint_table_cases(base, table)` gives one case per cell of a discrete joint table, for example an Hs-Tp scatter diagram, with `parameters.probability`. The table is `{"paths": [...], "cells": [{"values": [...], "weight": w}]}`. Weights are counts or probabilities and are divided by their sum. A zero-weight cell gives no case, and a repeated cell is refused; numbers are compared as floats, so `1` and `1.0` are the same cell. Cell values follow the rules of `full_factorial`: NaN, None, booleans, numeric text, dates, times and complex values are refused. A weight must be a finite real number of at least zero.
- `joint_table_sample(base, table, n_samples=..., seed=...)` draws seeded cases from the same table. A cell can repeat, so the `case_id` includes the sample index.
- `dump_yaml(cases, path)` writes the cases as one YAML list.

The expanders supply no engineering values. Every number comes from the base spec and the ranges.
The pile axial generator (`geotechnical.pile_axial_cases`, #7316) and the mudmat generator (`geotechnical.mudmat_vhm`, #7319) use the same section names.

## OrcaFlex bridge

`parametrics.case_spec_orcaflex.to_modular_spec(case)` turns one case into a validated `solvers/orcaflex/modular_generator` `ProjectInputSpec`; `to_modular_dict(case)` gives the data before validation.
It needs `analysis.solver: orcaflex` and covers `structure.type` `riser` (vessel, `line_types`, lines, each line's `buoyancy_zone` and `clump_attachments`, and `structure.clump_types`) and `mooring` (lines with segments; the host vessel goes to `generic`).

A neutral key is the generator field name plus its unit: `outer_diameter_m`, `mass_per_length_te_m`, `bending_stiffness_kn_m2` (line type), `bending_stiffness_kn_m_rad` (end connection), `pressure_kpa`, `pretension_kn`, `lay_azimuth_deg`.
Environment keys are `water_depth_m` (required), `water_density_te_m3`, `seabed` (`slope_deg`, `normal_stiffness_kn_m_m2`, `shear_stiffness_kn_m_m2`), `wave` (`theory`, `height_m` for a regular wave or `hs_m` for a spectral one, `period_s`, `tp_s` or `tz_s`, `heading_deg`, `gamma`, `stream_order` for a Dean stream wave), `current` (`surface_speed_m_s`, `heading_deg`, `profile`) and `wind` (`speed_m_s`, `heading_deg`).
Headings pass unchanged as the generator's `direction`. `analysis` takes `time_step_s` and `stages_s`.

The bridge refuses any other key, so a value in another unit (`mass_per_length_kg_m`) is not dropped or passed through unconverted. It also refuses `analysis.duration_s`: the generator's `Simulation` has no total-duration field, and pydantic would drop it without a message. The generator's `WaveTrain` has no stream-order field either, so the bridge writes `stream_order` (a whole number of at least 1, Dean stream only) as `raw_properties.WaveTrains[0].WaveStreamFunctionOrder`, which the environment builder reads.
The tests rebuild the catenary riser template (`docs/domains/orcaflex/library/templates/riser_catenary/spec.yml`) and the four-leg mooring example (`docs/domains/orcaflex/examples/modular/typed/load_offset_spread/spec.yml`) from neutral cases. Both give the same validated spec as the checked-in files. The buoyancy tests rebuild the clump types and module attachments of the lazy-wave template (`docs/domains/orcaflex/library/templates/riser_lazy_wave/spec.yml`) and the buoyancy zone of the typed zone example (`docs/domains/orcaflex/examples/modular/typed/riser_lazy_wave_zone/spec.yml`). That template's `simulation.duration: 42` is one such dropped key.

## MoorDyn writer

`parametrics.case_spec_moordyn.to_moordyn_input(case)` writes one case as a MoorDyn v2 input file, and `static_fairlead_loads(case)` solves its statics with the optional MoorDyn 2.7.2 package (`mooring-dynamics` extra). It needs `analysis.solver: moordyn` and covers `structure.type: mooring`.
Each line runs from a fixed `anchor` to a coupled `fairlead` (`position_m`, global, z up from still water). Its segments run from the anchor; consecutive segments are joined by a massless free point.
Each segment gives `length_m`, `number_of_segments`, `hydrodynamic_diameter_m`, `mass_per_length_kg_m` (in air), `axial_stiffness_kn`, the four Morison coefficients, one of `axial_damping_ratio` and `axial_damping_n_s`, and `property_basis`. `bending_stiffness_n_m2` is optional.
`environment` takes `water_depth_m` and `water_density_kg_m3` (both required); `soil` takes `seabed_friction_coefficient` (required) and `seabed_stiffness_pa_m`, `seabed_damping_pa_s_m`; `analysis` takes `time_step_s` (required) and the initial-condition settings `ic_time_step_s`, `ic_max_time_s`, `ic_threshold`, `ic_drag_scale`.

`environment.current` is optional: `surface_speed_m_s`, `heading_deg` (the direction the current flows towards, anticlockwise from global x, as the OrcaFlex bridge passes it to `RefCurrentDirection`) and `profile` as `[[depth_m, factor], ...]`, all three required. The profile starts at depth 0 with factor 1, its depths increase, and its last depth reaches the seabed, so MoorDyn never holds the end value below the table. It is written as MoorDyn `Currents = 1` with `current_profile.txt` beside the input file (`to_moordyn_current_profile(case)`; rows `z ux uy uz`, MoorDyn-C water kinematics documentation, "Currents = 1 (Steady Currents Grid)", v2.7.2).
MoorDyn 2.7.2 reads the current profile after its initial-condition solve (its log reads "Water kinematics for runtime"), so the line settles in the current during the hold that follows: 20 s by default with a current, 2 s in still water. With a current, `static_fairlead_loads` raises unless the mean fairlead force of the last quarter of the hold agrees with that of the third quarter within 0.1 % of the line tension. Each line result also gives `F_kn`, the force of the line on the fairlead as `[x, y, z]`.
For a neutrally buoyant 0.1 m line (Cd 1.2) held level over a 100 m span at 50 m depth, with 0.05 % slack, in a 1 m/s uniform current normal to the chord, MoorDyn gives a transverse fairlead force of 3.0714 kN. The hand value is (q0 / 2) times the integral of cos^2(theta) over a parabola of the same arc length, with q0 = 0.5 rho Cd d U^2: 3.0719 kN, a difference of 0.02 % (test tolerance 1 %). A 2 s hold in that current is refused as unsettled.

`environment.wave` is optional: one regular wave with `theory: airy`, `height_m` (crest to trough), `period_s` and `heading_deg` (the direction the waves travel towards, anticlockwise from global x, as the OrcaFlex bridge passes it to `WaveDirection`), all four required. It is written as MoorDyn `WaveKin = 7` (summing component waves) with `wave_frequencies.txt` beside the input file (`to_moordyn_wave_frequencies(case)`; rows `omega re(a) im(a) beta`, the first at 0 rad/s, MoorDyn-C water kinematics documentation, "WaveKin = 7", v2.7.2). The one component has amplitude `height_m / 2` and zero phase, so MoorDyn's surface is `zeta = a sin(omega t - k (x cos(beta) + y sin(beta)))`, with Wheeler stretching to the instantaneous surface (MoorDyn `source/Waves/SpectrumKin.cpp`, v2.7.2).
`wave_kinematics(case, points_m, times_s)` returns the elevation, velocity and acceleration MoorDyn applies at given points and times, with the fairleads held still. For a 4 m, 20 s wave heading 30 degrees in 100 m of water (k h about 1.2), the MoorDyn values at four points and five times equal linear wave theory with the finite-depth dispersion relation and the same stretching within 1e-6 of omega a (velocity) and omega^2 a (acceleration). A point above a trough takes the surface kinematics, because MoorDyn holds the stretched depth at or below 0. `static_fairlead_loads` refuses a wave case, which has no static state. The line response in a wave is not established: no comparator for the dynamic fairlead tension is held.
A JONSWAP sea has `theory: jonswap`, `hs_m`, `tp_s`, `gamma` (1 to 7, the range over which the `digitalmodel._jonswap` energy normalisation is qualified, #2543), `heading_deg`, the band `omega_min_rad_s` and `omega_max_rad_s`, `components` (integer >= 1) and `seed` (integer >= 0), all required. The shape is the SIMA JONSWAP shape (SIMO / Modelling / Environment / Waves / JONSWAP Spectra, section 1: beta 5/4, sigma 0.07 / 0.09) scaled so the full spectrum holds Hs^2/16. The band is cut into equal bands; each component sits at a band midpoint with amplitude `sqrt(2 S d_omega)` and a phase drawn on [0, 2 pi) by `numpy.random.default_rng(seed)`, written as `re = a cos(phase)`, `im = a sin(phase)` (MoorDyn reads `atan2(im, re)`, `SpectrumKin.cpp` v2.7.2). Energy outside the band is not represented and the sea is long-crested.
For Hs 4 m, Tp 10 s, gamma 3.3 and 60 components on 0.2-2.0 rad/s, the component variance is 0.99176 m^2 against the band integral of 0.99206 m^2 (adaptive quadrature in the test, 0.03 % apart; test tolerance 0.5 %); the band holds 99.2 % of Hs^2/16. MoorDyn's elevation, velocity and acceleration at four points and four times equal the linear superposition of the written components with Wheeler stretching on the summed surface, within 5.6e-8 m in elevation (tolerance 4e-7 m) and 1e-6 of the omega a and omega^2 a scales. The line response in an irregular sea is not established for the same reason as for a regular wave.
The writer refuses any other key. It also refuses wind, which it does not produce, so such a case would otherwise run without them and without a message. Pretension is refused too, because MoorDyn has no winch and the geometry sets the tension.
A join is started on a level run from the anchor and then a straight rise to the fairlead. A join started on the straight chord left MoorDyn's initial-condition solve in a false state: the horizontal fairlead tension was 191.7 kN instead of 402.1 kN, with 7 m/s^2 remaining. `static_fairlead_loads` raises if the net force on a join, or (in still water) the change of horizontal tension along a line on a frictionless bed, exceeds 0.1 % of the line tension.
For the 76 mm MoorPy 1.3.0 chain (800 m, 760 m span, 150 m depth, 80 segments), the test gives the repository catenary H and T within 0.05 % and the recorded single-line adapter result (H 402.0558 kN, T 549.6846 kN) within 0.02 %. The same line split into 300 m and 500 m sections gives the same H and T within 0.1 %.

## Environmental load cases

`data_systems.environmental_load_cases.to_case_specs(load_cases, base)` puts each case of the #7288 load-case matrix into a copy of a neutral base spec (#7288).
The load case fills `environment.wave` (`hs_m`, `tp_s`, `heading_deg`), `environment.wind` (`speed_m_s`, `heading_deg`) and `environment.current` (`surface_speed_m_s`, `heading_deg`), and adds its keys and provenance to `load_case`.
The base gives the rest: water depth, seabed, the wave `theory` (required) and its parameters such as `gamma`, and the current `profile`. The one current speed of a load case is the surface speed of that profile, so a base profile whose first point is not depth 0 with factor 1 is refused (a factor of 0.5 there would halve the load-case speed). The base's `parameters` record, for example from `full_factorial`, is kept and `environmental_load_case` is added to it.
A base value the load case would set, or a second wave height or period (`height_m`, `period_s`, `tz_s`), or `parameters.environmental_load_case`, is refused rather than overwritten.
Each load-case value is checked with `digitalmodel.common.validate` before it is copied: Hs, wind speed and current speed finite and non-negative, Tp finite and positive, each direction finite and wrapped to [0, 360). A missing, None, NaN, boolean, complex, masked, time or text value is refused with `CaseSpecError` naming its key, as are a malformed or duplicate load case. The tests send every case of an 18-case matrix (3 governing types x 3 headings x 2 alignments) through the OrcaFlex bridge.

## Example dataset

`parametrics.case_spec_examples.load_case_spec_examples()` reads `data/case_spec_examples/` (`data.json`, `schema.json`, `sources.yml`), and `example_case(id)` returns a copy of one case for the expanders.
Each numeric value of a case is either cited in `value_sources` (dotted path, source id and locator) or listed in `example_inputs` as an illustrative choice. The loader refuses a value with neither or with both, a path that holds no number, an unknown source, and a case that its solver's writer refuses.
The first example, `moordyn_chain76_single_line`, is the 76 mm chain line of the MoorDyn writer test. Its line properties come from the MoorPy 1.3.0 `lineProps.chain` coefficients, and its geometry, seabed and solver settings are example inputs. The test writes a 6-case matrix (3 fairlead positions x 2 segment counts) through `to_moordyn_input`.

## Not yet covered

Structures other than riser and mooring, writers for solvers other than OrcaFlex and MoorDyn, short-crested (spread) MoorDyn seas, a dynamic fairlead-tension comparator in waves, dynamic (time-varying) currents and vessel bodies, riser and OrcaFlex examples in the example dataset, and parametric joint distributions such as a fitted Hs-Tp model (#7287). The joint table and the correlation matrix come from the caller; this module supplies no metocean values.
