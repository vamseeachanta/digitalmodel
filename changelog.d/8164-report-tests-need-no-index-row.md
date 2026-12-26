- reporting (#8157, follow-up to #8164): twelve report tests (hipps,
  installation_pamphlet, jacket_topside, pipelay, riser_study, river_currents,
  safety_case, structural_analysis, subsea_pipeline, tank_gauging, well_barriers,
  well_tubulars) now check that the report folder holds `index.html` instead of
  a `docs/README.md` row. A guard scans `test_*.py` and `*_test.py` under
  `tests/` for positive `in` and `assertIn` checks that require a module page
  in that table. It recognizes literal paths, f-strings, split paths and plain
  variables. It does not follow attributes, trace control flow or check
  `.count()`. The shared kit dropped its row check in #8446.
