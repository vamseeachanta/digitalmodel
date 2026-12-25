# Pipelay installation inputs

Cited S-lay analysis input rows and their schema (#7300). Load them with
`digitalmodel.data_systems.pipelay_cases.load_pipelay_installation`; expand them
into solver-neutral case specs with `pipelay_cases.base_case_spec` and
`pipelay_cases.expand_matrix`. Related analysis work:
[`docs/domains/pipeline-installation/`](../../docs/domains/pipeline-installation/).

| Row | Stinger | Water depth (m) | OD (mm) | Wall (mm) | Stinger radius (m) | Tensioner set tension (kN) | Line length (m) |
|---|---|---|---|---|---|---|---|
| `e01-simple-stinger` | simple geometry, rigid | 100 | 250 | 15.000 | 150 | not established | 595.000 |
| `e02-hinged-stinger-piggyback` | rigid, hinged | 100 | 300 | 20.000 | 124 | 240 | 620.000 |
| `e03-detailed-hinged-stinger` | hinged, built from frame lines | 100 | 250 | 15.000 | not established | 150 | 703.776 |

Table 1. Rows in `data.json`. Wall is (OD - ID) / 2. Line length is the sum of
the example's `Pipe` sections, the tensioner slider sections included. The
E01 radius is on the vessel's simple support path; the E02 radius is on the
simple support path of the hinged `Stinger Buoy` (one 50 m section, no straight
section). E03 gives each support as an explicit position on a frame line, and
no radius is stated, so its radius is not established. The
tension is the winch's specified tension in the example's final stage; it is a
set point, not a tensioner capacity.

All three rows come from the public Orcina E-series example models
(`sources.yml`). They are example inputs, not field lay designs. E01 fixes the
pipe end on the vessel, so it carries no tension value. The E02 piggyback cable,
the stinger buoys, hinges and frame members stay in the source models.

Not established: tensioner capacity, ramp angle, stinger radius of the
frame-built E03 stinger, pipe steel grade and SMYS, J-lay and reel-lay rows,
and published field lay-vessel data. Study axes passed to the generator are the
caller's and are recorded in each case's `parameters`.
