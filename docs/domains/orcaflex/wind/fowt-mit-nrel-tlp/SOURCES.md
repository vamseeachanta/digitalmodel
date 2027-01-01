# Public reference data: NREL 5 MW reference turbine on the MIT/NREL tension-leg platform

`basis.yml` in this folder records numbers read from the OpenFAST regression-test inputs. Every value carries its unit and a file and line locator. No source file is redistributed.

## Sources

1. OpenFAST (GitHub repository OpenFAST/r-test), commit `dd5feaaaa500ba7283140107806300d551cff0a7`, folder `glue-codes/openfast/5MW_TLP_DLL_WTurb_WavesIrr_WavesMulti`. The files used are:
   - `5MW_TLP_DLL_WTurb_WavesIrr_WavesMulti.fst`
   - `NRELOffshrBsline5MW_MIT_NREL_TLP_HydroDyn.dat`
   - `NRELOffshrBsline5MW_MIT_NREL_TLP_ElastoDyn.dat`
   - `NRELOffshrBsline5MW_MIT_NREL_TLP_ElastoDyn_Tower.dat`
   - `../5MW_Baseline/NRELOffshrBsline5MW_Blade.dat` (distributed blade mass, recorded in `../nrel5mw-rotor/blade_mass.yml`)
   - `NRELOffshrBsline5MW_MIT_NREL_TLP_MAP.dat`

   They were retrieved on 2026-12-25 under the Apache License 2.0. Only the numerical values are used.

2. The same commit, folder `glue-codes/openfast/5MW_Baseline/HydroData`: WAMIT `tlpmit.hst`, `tlpmit.1` and `tlpmit.3`, named by line 18 (PotFile) of the HydroDyn input above. `generator_data.yml` holds their hydrostatic, radiation and wave-excitation values (headings 0 to 180 deg in 30 deg steps) and the strip-theory member. `wave_excitation_all_headings.csv` holds the wave excitation at every heading of the `.3` file (-180 to 180 deg in 10 deg steps, modes 1 to 6); `generator_data.yml` pins it by its SHA-256. It is written by `scripts/fowt/extract_wamit_platform_generator_data.py mit_nrel_tlp`, which refuses any file whose SHA-256 differs from the pinned digest. Retrieved on 2026-12-26 under the Apache License 2.0.

3. The same commit and the five ElastoDyn, tower, blade, HydroDyn and MAP files of the case: `system.yml` holds the rigid whole-system mass, centre of gravity and inertia (aggregated as for OC3-Hywind), the centre of buoyancy of the HydroDyn member, the eight MAP tendon fairleads and anchors (two at each of 0, 90, 180 and 270 deg), and the nominal hull length. It is written by `scripts/fowt/extract_mit_nrel_tlp_system_data.py`, which refuses any file whose SHA-256 differs from the pinned digest. Retrieved on 2026-12-26 under the Apache License 2.0. `digitalmodel.floating_wind.mit_nrel_tlp_orcaflex_spec.build_mit_nrel_tlp_spec` joins `basis.yml`, `system.yml` and `generator_data.yml` into an OrcaFlex generator spec.

## Not established

- Comparison of the system mass with the definition report. The system mass in `basis.yml` is the sum of the ElastoDyn masses (`mass_components`); the blade mass depends on the integration rule by 0.41 % (see `../nrel5mw-rotor/blade_mass.yml`), and mooring line mass is excluded.
- Nominal line diameter: the MAP input gives the volume-equivalent diameter only.
- Minimum breaking load.
- Fairlead pretension. As elastic bars, the eight tendons (EA 1.5E9 N, 151.73 m unstretched over a 152.11 m span) carry 3833.3 kN each at the top, 30,667 kN in all, against a buoyancy surplus of 31,250 kN (1025 kg/m³ × 12179.6 m³ less the system mass). The remainder closes at a 7 mm heave rise; `fowt_static_checks.equilibrium`, which solves a tendon as an elastic bar below a span of 1e-6 L, gives 7.145 mm and a mean tendon tension of 3904.0 kN at that rise. This is a balance of the inputs, not a published pretension.
- Report values, because the definition report was not read for this file.
- Member drag in the OrcaFlex spec: the HydroDyn member drag (SimplCd 0.6, SimplAxCd 1.0) is not modelled.
