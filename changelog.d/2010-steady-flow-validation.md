- process_piping, field_development, infrastructure.utils.pipe_friction
  (#2010): steady single-phase pipe flow validated against independent
  references (Colebrook over Re 5e3-1e8 and eps/D 1e-6-1e-2, fully rough and
  Blasius limits, Hagen-Poiseuille, rho g dz, RK4-integrated isothermal gas
  momentum) in `tests/process_piping/test_steady_flow_validation.py`;
  cases, criteria and disagreements in
  `docs/domains/process-piping/steady-flow-validation.md`. Swamee-Jain is
  within 2.83 % of Colebrook on the grid. The gas inlet-density branch
  under-predicts the drop by up to 5.1 % below its 10 % switch (reported,
  not changed). `pipe_friction.swamee_jain_friction_factor` and
  `darcy_weisbach_pressure_drop` now raise ValueError for non-finite inputs,
  negative roughness, and (onshore) eps/D above 1e-2 instead of returning NaN.
  No transient, multiphase or leak-detection claim.
