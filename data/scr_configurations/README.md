# Steel catenary riser configurations

Cited steel catenary riser (SCR) input rows and their schema (#7289). Load them
with `digitalmodel.data_systems.engineering_databases.load_scr_configurations`;
expand them into solver-neutral case specs with
`digitalmodel.data_systems.scr_cases`.

| Row | Host | Top | Water depth (m) | OD (mm) | Wall (mm) | Hang-off from vertical (deg) | Line length (m) |
|---|---|---|---|---|---|---|---|
| `a05-semisub-flexjoint` | semisubmersible | flex joint | 1999.488 | 231.775 | 25.400 | 7 | 3233.928 |
| `a05-semisub-tsj` | semisubmersible | tapered stress joint | 1999.488 | 231.775 | 25.400 | 7 | 3233.928 |
| `a05-spar-flexjoint` | spar | flex joint | 1798.320 | 219.075 | 19.050 | 8 | 2990.088 |

Table 1. Rows in `data.json`. Wall is (OD - riser pipe ID) / 2. The hang-off
angle is in vessel axes; the host trim (2 deg semisubmersible, 6 deg spar) is
not applied.

All three rows come from the public Orcina A05 example models (`sources.yml`).
They are example inputs, not field designs. Every row carries
`straked_section`, the run of `Straked` sections that follows the End A
section (`07_lines.yml` and `05_line_types.yml`), lengths summed: 1219.505 m
(4001 ft) on the semisubmersible flex-joint line and the spar line, 1213.104 m
(3980 ft) on the stress-joint line. It starts at the end of the End A section
(`start_arc_length_m`), has the riser pipe OD and bore, the source Cdn 1.6 and
Cdz 0.25, and the two layers of the source coating "Coating and Strake"
(`02_var_data.yml`, `Coatingsorlinings`), inner layer first: 6.096 mm
(0.02 ft) at 922.663 kg/m3 (57.6 lb/ft3), then 24.384 mm (0.08 ft) at
1281.477 kg/m3 (80 lb/ft3). The source gives the strakes only through this
coating and the Cdn; strake geometry (height, pitch, starts) is not held. The loader refuses a row without it, an OD or bore other than the
riser pipe's, a start other than the End A section length, a run that leaves
no riser pipe between it and the flowline, an empty layer list, and a Cdn
other than the one `normal_drag` gives the line type. Every row carries
`axial_drag`, the source Cdz of each line type on the line in the order of
`normal_drag` (`05_line_types.yml`): 0 for `Flexjoint`, `TSJ`, `Riser Pipe`
and `Flowline`, 0.25 for `Straked`. The loader refuses a negative or
non-finite Cdz, line types other than those of `normal_drag` or in another
order, and a straked Cdz other than the straked section's. The
`a05-semisub-tsj` row carries `stress_joint`, the End A section of line type
`TSJ`: 9.144 m long (30 ft) with 0.549 m target segments, bore 180.975 mm and
no coating. Its OD follows the "TSJ Profile" table, arc length from the
section start against OD: 347.472 mm at End A to the 231.775 mm riser pipe at
9.144 m (wall 83.249 mm to 25.400 mm). The table holds only these two points;
the interpolation between them is the solver's and is not recorded here. Each row carries `normal_drag`: the
models' "Generic Drag" table of normal drag coefficient Cdn against Reynolds
number (16 points, Re 1e4 to 2.5e7, Cdn 1.2 falling to 0.4 at Re 5.1e5 and
rising to 0.7), the solver's Reynolds-number basis ("Flow direction"), the
kinematic viscosity (15e-6 ft^2/s, 1.3935456e-6 m^2/s) and the Cdn of each line
type on the line. The straked sections use a constant Cdn of 1.6 instead of
the table. The two flex-joint rows carry
the End A flex-joint table (`flex_joint_stiffness`: deflection angle in deg
against restoring moment in N.m, from the models' "Flexjoint Stiffness"
variable data, kip.ft converted at 1 kip.ft = 1355.8179483314 N.m): 30 points
to 14.99 deg for the semisubmersible and 25 points to 15 deg for the spar. The
stress-joint row's End A is fixed in bending (`Infinity`) and has no table.
The loader refuses a `tapered_stress_joint` row without `stress_joint`, a
`stress_joint` on any other row, and a profile that does not start at 0, end at
the section length and the riser pipe OD, or keep its OD above the bore.
The two flex-joint rows also carry `flex_joint_section`, the first section
of the line at End A (line type `Flexjoint` in `07_lines.yml` and
`05_line_types.yml`): 2.743 m long (9 ft), target segments 0.549 m (1.8 ft,
semisubmersible) and 0.305 m (1 ft, spar), the riser pipe OD and the
180.975 mm riser pipe bore, and no coating. The loader refuses a `flex_joint`
row without `flex_joint_section`, the field on any other row, a bore at or
above the OD, an OD other than the riser pipe OD, and a section as long as the
line.
Every row also carries `flowline_section`, the last run of `Flowline`
sections at End B (`07_lines.yml` and `05_line_types.yml`), lengths summed:
426.720 m (600 ft + 800 ft, semisubmersible lines) and 612.648 m (410 ft +
1600 ft, spar), the riser pipe OD, the `flowline_id_m` bore, and the riser
pipe's coating (0.006 m, 57.6 lb/ft3 = 922.663 kg/m3). The loader refuses a
row without it, an OD other than the riser pipe OD, a bore other than
`flowline_id_m`, and a flowline that leaves no riser pipe after the End A
section.

## Reproduce the A05 section boundaries

Each row's `source_sections` preserves the order, line type, length and target
segment length from End A to End B. The public Orcina A05 models (OrcaFlex
11.5e, 2026-01-18 conversion) give the units in `01_general.yml` and the
three columns in `07_lines.yml` under `LineType, Length, TargetSegmentLength`.
The conversion uses 0.3048 m/ft (international foot assumed, NIST SP 811,
2008 edition, Appendix B.8, foot).

For a flex-joint row, supply the usual layout without `segment_length_m` and
call `modular_case(row_id, layout=layout, use_source_segments=True)`.
The default still takes a caller target after End A and writes four sections.
The loader checks the top section, the order and lengths of the runs and
the total length. The End A, straked, pipe and flowline line types must have
four distinct names, and `modular_case` maps the sections to roles by position
(End A section, then the three runs), not by name. Targets must be positive and at most the section length
and 50 m (the modular generator's `RiserSection` limit).

| A05 line | Sections | Hand sum in ft, End A + straked + pipe + flowline | Length (m) |
|---|---:|---|---:|
| Semisubmersible, flex joint | 19 | 9 + 4001 + 5200 + 1400 = 10610 | 3233.928 |
| Semisubmersible, tapered joint | 19 | 30 + 3980 + 5200 + 1400 = 10610 | 3233.928 |
| Spar, flex joint | 33 | 9 + 4001 + 3790 + 2010 = 9810 | 2990.088 |

Table 2. Section counts and line lengths from the A05 models.

On the semisubmersible flex-joint line, section 13 spans 820 ft × 0.3048
= 249.936 m. On the spar, section 25 spans 800 ft × 0.3048 = 243.840 m.
Both have a target of 2 ft × 0.3048 = 0.6096 m. The test
`tests/data_systems/test_scr_source_sections_7289.py` compares every
catalogue entry and both generated YAML schedules with A05 to a relative
tolerance of 1e-12. Actual solver segment counts and mesh convergence are
not established. The writer still refuses the tapered joint because its
interpolation is not established.

Published case-study design bases (two semisubmersible, one FPSO; water
depth, OD and wall only) are in `data/scr_design_bases/`, and
`scr_cases.cited_design_basis_ranges` reads cited ranges from them.

Not established: as-built field SCR configurations, TLP hosts, site touchdown
soil, and cited ranges wider than those design bases. Study axes passed to
the generator are the caller's and are recorded in each case's `parameters`.
