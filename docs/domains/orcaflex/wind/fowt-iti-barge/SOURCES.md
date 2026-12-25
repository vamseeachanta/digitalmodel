# Public reference data: NREL 5 MW reference turbine on the ITI Energy barge

`basis.yml` in this folder records numbers read from the OpenFAST regression-test inputs. Every value carries its unit and a file and line locator. No source file is redistributed.

## Sources

1. OpenFAST (GitHub repository OpenFAST/r-test), commit `dd5feaaaa500ba7283140107806300d551cff0a7`, folder `glue-codes/openfast/5MW_ITIBarge_DLL_WTurb_WavesIrr`. The files used are:
   - `5MW_ITIBarge_DLL_WTurb_WavesIrr.fst`
   - `NRELOffshrBsline5MW_ITIBarge4_HydroDyn.dat`
   - `NRELOffshrBsline5MW_ITIBarge4_ElastoDyn.dat`
   - `NRELOffshrBsline5MW_ITIBarge4_MAP.dat`

   They were retrieved on 2026-12-25 under the Apache License 2.0. Only the numerical values are used.

## Not established

- System mass: the files give the platform mass only.
- Nominal line diameter: the MAP input gives the volume-equivalent diameter only.
- Minimum breaking load.
- Fairlead pretension.
- Report values, because the definition report was not read for this file.
- OrcaFlex builder: none exists for this platform.
