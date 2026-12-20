- tests (#5278): three tests written for an absent OrcFxAPI no longer start
  licensed work on a host where it is installed: the CALM buoy
  "without OrcaFlex" validation (`Model`, `LoadData`, `CalculateStatics`), the
  OrcaWave report builder's ImportError check (`Diffraction`) and the
  diffraction CLI `compare` test (`Model`). New
  `scripts/ci/orcfxapi_reach_audit.py` finds unmarked tests that reach OrcFxAPI
  through `src` helpers, which the static solver-marker contract does not trace.
