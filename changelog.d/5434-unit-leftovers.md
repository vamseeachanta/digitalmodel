- asset_integrity.pipeline_skill (#5434): `ffs_safe_pressure_mpa` of a corroded pipe
  is the Barlow pressure of the remaining wall times the hoop design factor F;
  323.9 x 12.7 mm X65 with 5 mm corrosion reads 15.405 MPa, not 21.395 MPa.
  `design_factor` (F) is an input in (0, 1], default 0.72.
- Legacy `PlateBuckling` (#5434): t/s and the other ratios are no longer rounded to
  0.01 before use; sigma_E at t = 20 mm, s = 0.8 m was 1.44 times exact.
- structural.fatigue S-N curves (#5434): BS 7608 and AWS D1.1 rows come from the
  shared catalogue with their edition (BS class B m = 4; AWS A about 10 times
  higher); AWS C1 is refused. The signal-processing SNCurve uses the same BS rows.
- mooring component_database (#5434): wire rope MBL and EA come from the 6x36ws IWRC
  rows of aqwa/wire.csv, other inputs are refused; chain EA is 85.4 d^2 kN, not a
  modulus.
- OrcaFlex line CSVs and library (#5434): steel riser and pipeline EI and EA follow
  from OD, ID and E (EI was 9.8 to 12.8 times low); three other sections are marked
  not confirmed. The SCR catenary template is in te and kN, and the two unsourced
  library chain masses are marked and warned about.
