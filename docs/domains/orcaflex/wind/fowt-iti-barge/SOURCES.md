# Public reference data: NREL 5 MW reference turbine on the ITI Energy barge

`basis.yml` in this folder records numbers read from the OpenFAST regression-test inputs. Every value carries its unit and a file and line locator. No source file is redistributed.

## Sources

1. OpenFAST (GitHub repository OpenFAST/r-test), commit `dd5feaaaa500ba7283140107806300d551cff0a7`, folder `glue-codes/openfast/5MW_ITIBarge_DLL_WTurb_WavesIrr`. The files used are:
   - `5MW_ITIBarge_DLL_WTurb_WavesIrr.fst`
   - `NRELOffshrBsline5MW_ITIBarge4_HydroDyn.dat`
   - `NRELOffshrBsline5MW_ITIBarge4_ElastoDyn.dat`
   - `NRELOffshrBsline5MW_ITIBarge4_ElastoDyn_Tower.dat`
   - `../5MW_Baseline/NRELOffshrBsline5MW_Blade.dat` (distributed blade mass, recorded in `../nrel5mw-rotor/blade_mass.yml`)
   - `NRELOffshrBsline5MW_ITIBarge4_MAP.dat`

   They were retrieved on 2026-12-25 under the Apache License 2.0. Only the numerical values are used.

2. The same commit, folder `glue-codes/openfast/5MW_Baseline/HydroData`: WAMIT `Barge.hst`, `Barge.1` and `Barge.3`, with the HydroDyn input above. `generator_data.yml` holds their hydrostatic, radiation and wave-excitation values (headings 0 to 180 deg in 30 deg steps) and the strip-theory member. `wave_excitation_all_headings.csv` holds the wave excitation at every heading of the `.3` file (-180 to 180 deg in 10 deg steps, modes 1 to 6); `generator_data.yml` pins it by its SHA-256. It is written by `scripts/fowt/extract_wamit_platform_generator_data.py iti_barge`, which refuses any file whose SHA-256 differs from the pinned digest. Retrieved on 2026-12-26 under the Apache License 2.0.

3. The same commit and the six files of item 1 other than the `.fst`: `system.yml` holds the rigid whole-system mass, centre of gravity and inertia (platform, tower, nacelle and rotor, aggregated as for OC3-Hywind), the centre of buoyancy of the HydroDyn member, the eight MAP fairleads and anchors, and the nominal hull length. It is written by `scripts/fowt/extract_iti_barge_system_data.py`, which refuses any file whose SHA-256 differs from the pinned digest. Retrieved on 2026-12-26 under the Apache License 2.0. `digitalmodel.floating_wind.iti_barge_orcaflex_spec.build_iti_barge_spec` joins `basis.yml`, `system.yml` and `generator_data.yml` into an OrcaFlex generator spec; its still-water check settles the barge 0.127 m down under 2054.8 kN of mooring vertical load (256.8 kN per line), in line with the catenary solve under Vertical balance below.

## Not established

- Comparison of the system mass with the definition report. The system mass in `basis.yml` is the sum of the ElastoDyn masses (`mass_components`); the blade mass depends on the integration rule by 0.41 % (see `../nrel5mw-rotor/blade_mass.yml`), and mooring line mass is excluded.
- Vertical balance. The r-test barge is not in vertical balance at `PtfmVol0`. The buoyancy surplus (1025 kg/m³ × 6000 m³ less the system mass) is 933.28 kg. The eight lines pull down far more than that. Each line rests on the seabed from its anchor and hangs 146 m up to its fairlead, so the eight lines pull down at least 8 × 125.134 kg/m (wet) × 146 m = 146,157 kg. An elastic catenary solve with seabed contact, using the MAP line properties at the undisplaced position (span 397.15 m), gives 95.3 kN horizontal and 257.3 kN vertical per line, so 209,898 kg in all. The barge is therefore about 209 t out of balance. HydroDyn adds no preload (`AddF0` = 0, line 34) and its one Morison member is potential-flow (`PropPot` TRUE, line 110), so nothing else in the model carries the gap, and the barge settles lower when the simulation starts. Why the inputs leave this gap (platform mass, displaced volume or mooring) is not established.
- Nominal line diameter: the MAP input gives the volume-equivalent diameter only.
- Minimum breaking load.
- Fairlead pretension.
- Report values, because the definition report was not read for this file.
- The centre of buoyancy in `system.yml` (z = -2 m) is the centroid of the member cylinder (6400 m^3), not of PtfmVol0 (6000 m^3).
- Member drag in the OrcaFlex spec: the HydroDyn member drag (SimplCd 1.0, SimplAxCd 1.0) is not modelled.
- Why the WAMIT waterplane stiffness (C33 / (rho g) = 1600 m^2) times the 4 m draft (6400 m^3) differs from PtfmVol0 (6000 m^3). The definition report was not read; no explanation is taken from it.
