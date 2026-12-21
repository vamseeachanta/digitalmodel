# Wall thickness sweep

MAWP of a 1500 mm ID cylindrical shell for walls of 20 to 80 mm in 10 mm steps,
using `ASMEThicknessCalc.calculate_mawp` with a 3 mm allowance. Assumed inputs:
allowable stress 138 MPa, joint efficiency 1.0 (not code values). Output:
`output/mawp_vs_thickness.csv` and one APDL deck per thickness in
`output/decks/`. No chart is committed. No solver was run.

MAWP = S E t_c / (R + 0.6 t_c), t_c = wall - 3 mm, R = 750 mm.
Hand check at 20 mm: 138 x 17 / 760.2 = 3.086 MPa. At 80 mm: 138 x 77 / 796.2 = 13.346 MPa.

MAWP rises with wall, slightly less than linearly because of the 0.6 t_c term
in the denominator. The deck for each thickness is loaded at that thickness's
MAWP.
