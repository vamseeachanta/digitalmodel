# Pressure vessel design basis

Synthetic vessel: 1500 mm inner diameter, 10 MPa design pressure, 3 mm corrosion
allowance, 60 mm chosen wall. Assumed inputs: allowable stress 138 MPa, joint
efficiency 1.0 (neither is a code value). Run with `run.py`; output goes to
`output/`.

## Hand arithmetic

- Shell: t = P R / (S E - 0.6 P) = 10 x 750 / (138 - 6) = 56.82 mm, plus 3 mm = 59.82 mm. The 60 mm wall passes with 0.18 mm to spare.
- 2:1 ellipsoidal head: K = (2 + 2^2) / 6 = 1, t = P D K / (2 S E - 0.2 P) = 15000 / 274 = 54.74 mm, plus 3 mm = 57.74 mm.
- MAWP of the 60 mm wall: S E t_c / (R + 0.6 t_c) with t_c = 57 mm gives 138 x 57 / 784.2 = 10.03 MPa.
- Hydrotest: 1.3 x 10 = 13 MPa (factor 1.3 is the package default).

## Nozzles

The simplified area-replacement check (no pad) fails for both a 6 inch and a
16 inch nozzle (about 414 and 1047 mm2 available against 8316 and 20659 mm2
required). The reason: the 60 mm wall is sized almost exactly for pressure, so
the shell has almost no excess metal to offer. The summary lists the pad
thickness that would close the gap in this simplified method (about 54 mm).
That is a sign to use a thicker local shell or nozzle neck, not a design. Nozzle
pipe sizes (wall 10.97 and 21.4 mm) are illustrative.

## Files

- `output/design_summary.txt` all numbers above
- `output/pv_design.inp` APDL deck at design pressure, with thermal load
- `output/pv_hydrotest.inp` APDL deck at 1.3 x design pressure, allowable yield / 1.5

The decks run only on a licensed MAPDL host and were not run here.
