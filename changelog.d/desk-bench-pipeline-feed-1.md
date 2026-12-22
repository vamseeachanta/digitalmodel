- benchmarks/pipeline: scored benchmark of 86 cases for pipeline and riser
  calculations (DNV pressure containment, collapse, propagating buckle and
  local buckling; API RP 1111 burst, collapse, propagation and S-lay strain;
  DNV-RP-F105 free span; DNV-RP-F109 on-bottom stability), each with an
  independent expected value and source. 79 pass. The 7 recorded gaps are
  tracked in #5791 to #5795. A test checks that pipeline_pressure_dnv
  imports first (fixed in #5797).
