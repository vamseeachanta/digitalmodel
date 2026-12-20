- tests: value tests for the structural and fatigue gaps of #2674. `solvers/fea_model` now has a
  hand check on the line data it writes: a one-segment bar gives k = EA/L = 1.570796e5 kN/m
  (E 200 GPa, D 0.1 m, L 10 m), and a cantilever solved from the written EI and L gives the tip
  deflection P L^3/(3 EI) = 0.3395305 m for 1 kN. `fatigue_apps` load scaling carries a scaled
  tension through rainflow counting to Miner damage on ABS E (air): 2.907692e-6 above the knee and
  7.005775e-13 below it. `tests/test_plate_capacity.py`, skipped at collection since the removed
  `digitalmodel.analysis` import, runs again against
  `digitalmodel.infrastructure.calculations.plate_buckling` with hand values. No calculation
  changes.
