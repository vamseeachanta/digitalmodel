# WAMIT v7 output: floating hemisphere (WEC-Sim BEMIO example)

Source: WEC-Sim, `examples/BEMIO/WAMIT/Sphere/`, commit
`6a3ed0e3b58db70f9ef0f0571c824f2f125f81c4`
(https://github.com/WEC-Sim/WEC-Sim). Licence: Apache License 2.0,
Copyright the WEC-Sim developers (NREL and Sandia National Laboratories).
The WAMIT run is dated 05-Dec-2016.

Case. Hemisphere of radius 5 m in water depth 50 m (HBOT in
`sphere.pot`), body origin at global
z = -2 m (XBODY), VCG = 0, length scale ULEN = 1 m, g = 9.81 m/s^2,
heading 0 deg, all six modes, higher-order panel method (ILOWHI = 0).

Modification. `sphere.1` and `sphere.3` are cut down to 26 of the 420
wave frequencies to keep the repository small: omega = 0.1 to 2.0 rad/s
in 0.1 steps and 2.5, 3, 4, 5, 6, 8 rad/s, plus the zero- and
infinite-frequency added-mass lines (PER = -1 and 0). Kept lines are
byte-identical to the source. `sphere.hst`, `sphere.pot`, `sphere.frc`
and `sphere.mmx` are unmodified copies. No .4, .8 or .9 file exists for
this run.

Used by `tests/hydrodynamics/diffraction/test_wamit_files.py` (#4927).
