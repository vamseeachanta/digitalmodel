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
   - `../5MW_Baseline/HydroData/Spar.hst` and `../5MW_Baseline/HydroData/Spar.1` (WAMIT hydrostatics, added mass and radiation damping, in `generator_data.yml`)

   They were retrieved on 2026-12-25 under the Apache License 2.0. Only the numerical values are used.

`generator_data.yml` is written by `scripts/fowt/extract_oc3_generator_data.py` from the WAMIT files and the HydroDyn input; the script refuses any file whose SHA-256 digest differs from the pinned value. `tests/floating_wind/test_oc3_generator_data_7307.py` checks the WAMIT heave and roll hydrostatic terms against the closed forms of the HydroDyn member geometry (6.5 m waterline circle, displaced volume and its first moment): both agree within 0.19 %, the panel discretisation of the waterline. The reference volume, 8,029.21 m³, agrees with the member geometry to 1e-7 relative.

## Not established

- Comparison of the system mass with the definition report. The system mass in `basis.yml` is the sum of the ElastoDyn masses (`mass_components`); the blade mass depends on the integration rule by 0.41 % (see `../nrel5mw-rotor/blade_mass.yml`), and mooring line mass is excluded.
- Chain nominal diameter.
- Minimum breaking load.
- Fairlead pretension.
- Report values, because the definition report (Jonkman 2010, NREL/TP-500-47535) was not read for this file.
- OrcaFlex builder: none exists for this spar. `generator_data.yml` holds its hydrodynamic input; the wave excitation (`Spar.3`) and the strip-theory drag of the members are not extracted.
