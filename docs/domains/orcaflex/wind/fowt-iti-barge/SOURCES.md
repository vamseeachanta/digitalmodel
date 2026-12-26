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

2. The same commit, folder `glue-codes/openfast/5MW_Baseline/HydroData`: WAMIT `Barge.hst`, `Barge.1` and `Barge.3`, with the HydroDyn input above. `generator_data.yml` holds their hydrostatic, radiation and wave-excitation values (headings 0 to 180 deg in 30 deg steps) and the strip-theory member. It is written by `scripts/fowt/extract_wamit_platform_generator_data.py iti_barge`, which refuses any file whose SHA-256 differs from the pinned digest. Retrieved on 2026-12-26 under the Apache License 2.0.

## Not established

- Comparison of the system mass with the definition report. The system mass in `basis.yml` is the sum of the ElastoDyn masses (`mass_components`); the blade mass depends on the integration rule by 0.41 % (see `../nrel5mw-rotor/blade_mass.yml`), and mooring line mass is excluded.
- Nominal line diameter: the MAP input gives the volume-equivalent diameter only.
- Minimum breaking load.
- Fairlead pretension.
- Report values, because the definition report was not read for this file.
- OrcaFlex builder: none exists for this platform; `generator_data.yml` is its hydrodynamic input.
- Why the WAMIT waterplane stiffness (C33 / (rho g) = 1600 m^2) times the 4 m draft (6400 m^3) differs from PtfmVol0 (6000 m^3). The definition report was not read; no explanation is taken from it.
