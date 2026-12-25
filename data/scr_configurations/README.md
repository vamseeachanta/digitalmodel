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
They are example inputs, not field designs. The straked sections carry a
two-layer coating and strakes that are not recorded here; the drag table and
stress joint profile stay in the source models. The two flex-joint rows carry
the End A flex-joint table (`flex_joint_stiffness`: deflection angle in deg
against restoring moment in N.m, from the models' "Flexjoint Stiffness"
variable data, kip.ft converted at 1 kip.ft = 1355.8179483314 N.m): 30 points
to 14.99 deg for the semisubmersible and 25 points to 15 deg for the spar. The
stress-joint row's End A is fixed in bending (`Infinity`) and has no table.

Not established: published field SCR configurations, TLP and FPSO hosts, site
touchdown soil, and cited ranges for parametric studies. Study axes passed to
the generator are the caller's and are recorded in each case's `parameters`.
