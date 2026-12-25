# Low and Langley (OMAE 2006) fairlead-tension reference curves

Source: MoorDyn v2.7.2 test data, `tests/Mooring/lowe_and_langley_2006/Case 1.csv`
to `Case 3.csv` (https://github.com/FloatingArrayDesign/MoorDyn, tag `v2.7.2`,
commit `bfc8a9932f291a5744411855b11b51763f63808c`). BSD-3-Clause; the licence is
kept beside the data in `LICENSE-MoorDyn.txt`. The MoorDyn authors digitised the
curves from the published paper (Y. M. Low and R. S. Langley, "Dynamic Analysis
of a Flexible Hanging Riser in the Time and Frequency Domain", OMAE2006-92171)
with WebPlotDigitizer; the files are copied unchanged and renamed `case_1.csv`
to `case_3.csv`. The upstream directory name `lowe_and_langley_2006` is quoted
literally above.

Columns: time after the motion ramp (s), fairlead tension (kN).

Line (MoorDyn input `line.txt` of the same test): unstretched length 170 m;
anchor at (-100, 0, -55) m; fairlead at (0, 0, -5) m; water depth 100 m;
diameter 0.396 m; mass 165 kg/m; EA 500e6 N; EI 120.8e3 N m^2; normal Cd 1.0,
normal Ca 1.0, axial coefficients 0; water density 1000 kg/m^3; g 9.807 m/s^2.
Fairlead motion: amplitude 10 m, period 27 s, in x (case 1), y (case 2) or
z (case 3), ramped in over one period with a quintic smooth step.

MoorDyn's own test also checks the static end forces, which the paper
tabulates: fairlead (11.40, 0, 45.71) kN and anchor (-11.40, 0, 24.04) kN. The
0.2 kN is the acceptance criterion of MoorDyn's test, not an uncertainty given
in the paper.

The test module builds its own MoorDyn input from these values; it omits the
external wave kinematics of the upstream `line.txt`, which cases 1 to 3 do not
use. Its motion loop re-expresses the logic of the upstream C++ driver
`tests/lowe_and_langley_2006.cpp` in Python; no driver code is copied. That
driver carries its own copyright notice (Jose Luis Cercos-Pita), which must be
kept if its code is ever ported.
