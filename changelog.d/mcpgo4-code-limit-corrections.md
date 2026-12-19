- subsea.pipeline.api_rp_1111_installation: the fixed 0.5 % strain limit and its
  citation of API RP 1111 Section 6.2.1 are removed; the 2009 edition has no such
  limit. `slay_bending_check` applies Section 4.3.2.2, Equations (13) and (14), when
  all its inputs are given and returns `pass` None without them.
  `slay_allowable_bending_strain` now takes the pipe, pressure, ovality and safety
  factor. X65, D/t = 40, 300 m, 0.5 % ovality, safety factor 2: 0.50 % before, 0.17 % now.
- subsea.pipeline.pipeline_pressure_workflow: `api_internal_pressure_check` takes
  `pressure_basis` (hydrostatic_test, design or incidental), required with `df_burst`.
  The burst design factor limits the test pressure; the design pressure is limited to
  0.80 of that (API RP 1111, 2009, Section 4.3.1). A call with neither is unchanged
  (0.90 x 0.80 = 0.72, design pressure of a pipeline).
- subsea.pipeline.pipeline_pressure: in safety class low, `dnv_maop`,
  `dnv_pressure_containment_check` and `dnv_wall_thickness` include the system pressure
  test (DNV-OS-F101, October 2013, Table 5-3 note 2): the limit is 2.9 % lower.
  Classes normal and high are unchanged.
- subsea.pipeline.pipeline_pressure: new `api_arrestor_limit` gives the pressure and water
  depth for buckle arrestors with the factor 0.80 of API RP 1111 (2009) Equation (18).
- asset_integrity.dnv_rp_f101: `dnv_f101_single_defect` takes `temperature_c` and
  `smts_derating_psi`; above 50 degC the strength reduction is required (DNV-RP-F101,
  October 2010, Section 2.6). An SMTS above grade X80 is flagged `DNV_F101_SMTS_GT_X80`
  and is not accepted in Part A, Part B and interacting-defect results (Section 1.8).
