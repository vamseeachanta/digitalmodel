- reporting (PRO-122, #5438 second part): the items `docs/audits/report-verdicts-2026-12-20.md`
  left open are closed. Byte-pinned pages are rebuilt with their own generators, and their pins are
  renewed with only the display changed:
  - the drilling-riser operability explorer and monitor, the riser-joint acceptance explorer (0 yr
    campaign NOT EVALUATED; wall to three decimals), the wall-thickness, VIV and casing-design
    explorers, the riser pipe comparison, the pipeline FFS assessment, and the well tubulars and
    mooring analysis module reports;
  - a missing value reads "not evaluated", and a value beside its limit carries the digits that
    separate it from the limit.

  Test-pinned displays are corrected with their tests: catenary riser `N/A`, the seismic
  `screening_status` "pass" (no criterion; now "not_evaluated"), the vessel boundary dash, and
  OrcaWave QA missing data shown as FAIL. `tests/contracts/test_report_writers_never_pass.py` gives
  every registered writer a failed and a missing result, and fails on an unregistered new writer.
