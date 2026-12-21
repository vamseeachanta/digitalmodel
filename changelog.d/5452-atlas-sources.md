- parametric (PRO-126, #5452): `refresh.SOURCE_FILES` now lists every repository module an atlas
  response function runs that can change a value. Added: `common/limits.py` (8 atlases: it decides
  the pass/fail comparisons inside the engines), the free-span bilinear S-N curve and its
  DNV-RP-C203 tables, the VIV pipe section properties, and the FPSO chain coefficients, wave
  spectrum and OCIMF coefficients. `refresh.EXCUSED_SOURCE_FILES` names the modules that run but
  cannot change a value, each with its reason. `tests/parametric/test_atlas_source_trace.py`
  traces every response function and fails on a module that is neither declared nor excused.
  The 10 affected atlases are rebuilt; 9 grids are value-identical and the FPSO mooring grid moves
  by at most 4.59e-6 N (relative 8.9e-13). See `docs/audits/atlas-sources-2026-12-20.md`.
