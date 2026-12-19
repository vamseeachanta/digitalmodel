- structural.analysis: in safety class low the DNV-ST-F101 pressure containment check
  includes the system pressure test (DNV-OS-F101, October 2013, Table 5-3 note 2) and agrees
  with `subsea.pipeline.pipeline_pressure`. The factor is 1.07738 (1.046 x 1.03), before 1.046:
  utilisation is 3 % higher and the pressure limit 2.9 % lower. OD 500 mm, wall 20 mm, SMYS
  448 MPa, SMTS 531 MPa, no allowances: limit 33.402 MPa, before 34.404 MPa; at 34.0 MPa the
  utilisation is 1.018, before 0.988. `DesignFactors.gamma_sc_containment` is new. Classes
  medium and high, combined loading, collapse, propagation and DNV-ST-F201 are unchanged.
