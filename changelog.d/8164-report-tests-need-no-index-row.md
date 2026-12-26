- reporting (#8157, follow-up to #8164): twelve report tests (hipps,
  installation_pamphlet, jacket_topside, pipelay, riser_study, river_currents,
  safety_case, structural_analysis, subsea_pipeline, tank_gauging, well_barriers,
  well_tubulars) now check that the report folder holds `index.html` instead of
  a `docs/README.md` row. A new guard test reads every test file under `tests/`
  as Python and fails on an `in` test or `assertIn` of a
  `reports/modules/<name>/index.html` text against `docs/README.md`, in any
  quoting, wrapping or f-string form, with the path split or held in a plain
  variable. It does not follow attributes or other checks such as `.count()`,
  and it does not scan `scripts/reports/`; the open PR #8446 removes the shared
  kit's own row check there.
