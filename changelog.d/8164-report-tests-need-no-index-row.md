- reporting (#8157, follow-up to #8164): twelve report tests (hipps,
  installation_pamphlet, jacket_topside, pipelay, riser_study, river_currents,
  safety_case, structural_analysis, subsea_pipeline, tank_gauging, well_barriers,
  well_tubulars) now check that the report folder holds `index.html` instead of
  a `docs/README.md` row, and a new test fails if any test asserts such a row.
  The shared kit's own row check is removed in #8446.
