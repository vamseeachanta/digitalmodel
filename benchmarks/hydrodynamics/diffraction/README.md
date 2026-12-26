# Diffraction programs: cross-program benchmark

Every diffraction program in use is scored on the same public body against
`../diffraction_criteria.yaml`, by `digitalmodel.hydrodynamics.diffraction.diffraction_scorer`.
The criteria limits are defaults pending the owner's confirmation (#1825).

| Body | Analytical | Capytaine | pyHAMS | AQWA | OrcaWave |
|---|---|---|---|---|---|
| Truncated cylinder, r 1 m, draft 0.5 m, depth 10 m (`cylinder_r1_t0.5_d10`) | heave A33, B33 (Yeung 1981); hydrostatics | 3.1.0, 384 and 864 panels | 1.3.1, 384 and 864 panels | not run (#1825) | not run (#1825) |

Programs run on each benchmark body. AQWA and OrcaWave (licensed) join under #1825.

- `generate_cylinder.py` runs Capytaine and pyHAMS and writes the common-schema results (about 6 min on 4 threads).
- `score_cylinder.py` scores them and writes `cylinder_r1_t0.5_d10/scores.md`; a test keeps that page current.
- The cases `diffraction-cylinder-*` in `../cases.yaml` check each program against the analytical heave
  solution and the closed-form hydrostatics.

The analytical heave coefficients truncate the eigenfunction series at 60 modes. The one failing
analytical row, Capytaine heave damping at 3.25 rad/s, is 5.00793 % of the peak with 60 modes
against the 5 % limit, and the fail persists at 120 modes (5.14920 %). The verdict sits on the
limit: with 59 modes the difference is 4.99022 %, a pass. A test pins all three.

Two programs on one mesh are a representation check, not an independent validation; the analytical
column and the two-mesh convergence check are the independent evidence.
