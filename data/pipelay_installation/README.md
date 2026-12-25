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
| `e04-articulated-stinger` | articulated roller boxes | 100 | 250 | 15.000 | not established | not established | 703.776 |
| `e01-explicit-stinger` | explicit geometry, rigid | 100 | 250 | 15.000 | not established | not established | 595.000 |

Table 1. Rows in `data.json`. Wall is (OD - ID) / 2. Line length is the sum of
the example's `Pipe` sections, the tensioner slider sections included. The
E01 radius is on the vessel's simple support path; the E02 radius is on the
simple support path of the hinged `Stinger Buoy` (one 50 m section, no straight
section). E03 gives each support as an explicit position on a frame line, and
no radius is stated, so its radius is not established. E04 carries the pipe on
roller boxes (6D buoys with explicit supports) joined by constraints, so its
radius is not established either. The E01 explicit-geometry variant gives
13 support positions on the vessel (`explicit_support_count`) and states no
radius, so its radius is not established; its pipe, line and sea state equal
the simple-geometry row. The
tension is the winch's specified tension in the example's final stage; it is a
set point, not a tensioner capacity.

All five rows come from the public Orcina E-series example models
(`sources.yml`). They are example inputs, not field lay designs. The E01 rows and E04 fix the
pipe end on the vessel, so they carry no tension value. The E04 pipe is free
flooding (`contents_method`: sea water below the surface, empty above it), so
it states no contents density; the other rows hold uniform contents of
0 kg/m^3. The E02 piggyback cable,
the stinger buoys, hinges and frame members stay in the source models.

The E01 simple-geometry row also holds the vessel support path of the source
(`support_path`: origin, orientation and 11 supports with arclength and z offset).
`pipelay_cases.slay_stinger` writes it as the modular generator's `Stinger`
block; `pipelay_cases.slay_tensioner` writes a row's set tension as its
`Tensioner` block without a capacity. The other rows have no simple vessel
support path, so their stinger blocks are not established.

Not established: tensioner capacity, ramp angle, stinger radius of the
explicit-geometry E01, frame-built E03 and articulated E04 stingers, pipe steel grade and SMYS, J-lay and reel-lay rows,
and published field lay-vessel data. Study axes passed to the generator are the
caller's and are recorded in each case's `parameters`.
