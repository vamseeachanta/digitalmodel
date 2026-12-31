# Public reference data: NREL 5 MW on the OC3-Hywind spar

`basis.yml` and `generator_data.yml` in this folder record numbers read from the OpenFAST regression-test inputs. Every value carries its unit and a file and line locator. No source file is redistributed.

## Sources

1. OpenFAST (GitHub repository OpenFAST/r-test), commit `dd5feaaaa500ba7283140107806300d551cff0a7`, folder `glue-codes/openfast/5MW_OC3Spar_DLL_WTurb_WavesIrr`. The files used are:
   - `5MW_OC3Spar_DLL_WTurb_WavesIrr.fst`
   - `NRELOffshrBsline5MW_OC3Hywind_HydroDyn.dat`
   - `NRELOffshrBsline5MW_OC3Hywind_ElastoDyn.dat`
   - `NRELOffshrBsline5MW_OC3Hywind_ElastoDyn_Tower.dat`
   - `../5MW_Baseline/NRELOffshrBsline5MW_Blade.dat` (distributed blade mass, recorded in `../nrel5mw-rotor/blade_mass.yml`)
   - `NRELOffshrBsline5MW_OC3Hywind_MAP.dat`
   - `../5MW_Baseline/HydroData/Spar.hst`, `../5MW_Baseline/HydroData/Spar.1` and `../5MW_Baseline/HydroData/Spar.3` (WAMIT hydrostatics, added mass, radiation damping and wave excitation, in `generator_data.yml`)

   They were retrieved on 2026-12-25 under the Apache License 2.0. Only the numerical values are used.

`generator_data.yml` is written by `scripts/fowt/extract_oc3_generator_data.py` from the WAMIT files and the HydroDyn input; the script refuses any file whose SHA-256 digest differs from the pinned value. `tests/floating_wind/test_oc3_generator_data_7307.py` checks the WAMIT heave and roll hydrostatic terms against the closed forms of the HydroDyn member geometry (6.5 m waterline circle, displaced volume and its first moment): both agree within 0.19 %, the panel discretisation of the waterline. The reference volume, 8,029.21 m³, agrees with the member geometry to 1e-7 relative.

The wave excitation table holds the heading 0 surge, heave and pitch amplitudes and phases of `Spar.3` at its 100 periods. At the longest period, 125.664 s (ka = 0.004), the WAMIT heave amplitude 31.436 agrees with the Froude-Krylov heave force of the member geometry in 320 m water depth, 31.540 (both per ρgA), to 3.3e-3 relative. The test bound is 5e-3; it is a representation tolerance, not an engineering allowable. Diffraction is not represented by the comparator, so the agreement holds only in the long-wave limit; at 41.888 s the two differ by 2.1 %.

The strip-theory member entries (`member_joints`, `member_property_sets`, `member_simple_coefficients` and `members`) are the HydroDyn MEMBER JOINTS (lines 71-74), CYLINDRICAL MEMBER CROSS-SECTION PROPERTIES (lines 79-80), SIMPLE CYLINDRICAL-MEMBER HYDRODYNAMIC COEFFICIENTS model 1 (line 88) and MEMBERS (lines 113-115) tables. Three members run from z = -120 m to +10 m: 9.4 m diameter to -12 m, a taper to 6.5 m at -4 m, then 6.5 m. All three use the simple table (MCoefMod 1): transverse drag SimplCd 0.6, SimplCa 0.0 and PropPot TRUE, so added mass and wave excitation come from WAMIT and the members add viscous drag only. The frustum volume of the extracted members cut at the still-water line equals PtfmVol0 to 1e-6 relative.

The per-heading table holds all six modes of `Spar.3` at headings 0, 30, 60, 90, 120, 150 and 180 deg and its 100 periods. The test checks axisymmetry against the heading 0 amplitudes: surge and pitch scale with |cos b|, sway and roll with |sin b|, heave does not change, and yaw is nil. WAMIT meets this within 4.1e-5 of the heading 0 amplitude (test bound 1e-4, a panel-mesh representation tolerance, not an engineering allowable); the largest yaw amplitude is 5.7e-7. The same check holds at all 37 headings of `wave_excitation_all_headings.csv`.

`system.yml` is written by `scripts/fowt/extract_oc3_system_data.py` from the ElastoDyn, tower, blade, HydroDyn and MAP inputs under the same digest pins. It holds the rigid whole-system mass, centre of gravity and inertia (platform, tower, nacelle and rotor, aggregated as for the OC4 folder), the centre of buoyancy of the member frusta, the three fairleads and anchors of the MAP line and its `repeat 240 120` copies, and the nominal hull length (9.4 m, the largest member diameter). `digitalmodel.floating_wind.oc3_orcaflex_spec.build_oc3_spec` joins `basis.yml`, `system.yml` and `generator_data.yml` into an OrcaFlex generator spec. `tests/floating_wind/test_oc3_orcaflex_spec_7307.py` checks:

| Quantity | Value | Comparator | Agreement |
|---|---|---|---|
| System mass | 8,065,654.49 kg | `published.system_mass` in `basis.yml` | rel 1e-9 |
| Centre of buoyancy z | -62.066 m (member frusta) | -61.952 m from the WAMIT roll stiffness, C44/(ρg) = I_wp + V z_B | rel 1.8e-3 (panel tolerance 2.5e-3) |
| Still-water mooring vertical load | 1.6073 MN at heave +0.011 m | ρgV − Mg = 1.6111 MN, less the heave restoring change | rel 1e-6 |

Comparators of the OC3 spec checks; the 2.5e-3 bound is a panel-discretisation tolerance, not an engineering allowable.

## Yaw response

The three mooring lines still provide yaw stiffness. [Jonkman (2010), section 5](https://docs.nlr.gov/docs/fy10osti/47535.pdf#page=21) gives the line contribution at zero offset in Eq. 5-3 and the additional spring in Table 5-1. The hull spec has no added-stiffness field, so the model omits the additional HydroDyn AddCLin yaw spring (98.34 MN·m/rad). The model therefore underestimates yaw stiffness and does not reproduce the reference yaw period.

## Not established

- Comparison of the system mass with the definition report. The system mass in `basis.yml` is the sum of the ElastoDyn masses (`mass_components`); the blade mass depends on the integration rule by 0.41 % (see `../nrel5mw-rotor/blade_mass.yml`), and mooring line mass is excluded.
- Chain nominal diameter.
- Minimum breaking load.
- Fairlead pretension.
- Agreement with the definition report outside the yaw stiffness check above.
- Strip-theory drag in the OrcaFlex spec: `build_oc3_spec` writes the member drag as diagonal hull quadratic damping about the origin at still water level (`member_quadratic_damping`): surge and sway 339.726 kN/(m/s)², roll and pitch 1.498e8 kN·m/(rad/s)², heave and yaw 0. It acts on the hull velocity alone. Drag from wave and current kinematics and the surge-pitch coupling of the drag are not represented. `floating_wind.member_relative_drag.member_relative_drag_load` evaluates the same member drag with the relative velocity U(z) − (u + q z), so the departure can be stated for a given motion and flow: at u = 0.5 m/s and q = 0.01 rad/s in still water the coupled surge force is +22.498 kN against −84.931 kN from the diagonal damping, and the pitch moment −3242.842 kN·m against −14984.214 kN·m (closed-form column checks and an independent midpoint sum; no independent solver). The spec still writes the diagonal form.
- All 37 headings of `Spar.3` (-180 to 180 deg in 10 deg steps) are in `wave_excitation_all_headings.csv`, pinned in `generator_data.yml` by its SHA-256; `generator_data.yml` itself keeps the seven headings above. The axisymmetry relations check amplitudes only, so the phases are as written by WAMIT and no independent comparator checks them. At 125.664 s, the surge phase changes from 89.9997 deg at heading 0 to −90.0003 deg at heading 180 despite equal amplitudes to the test tolerance.
- Mooring normal drag: the MAP input gives Cdn -1.0 for a quasi-static line; the spec writes 0.
- Natural periods of the spec: no OC3 comparator is held in the repository (no linearisation file for this case).
