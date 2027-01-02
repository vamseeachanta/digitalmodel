# Pipelay installation inputs

Cited S-lay analysis input rows and their schema (#7300). Load them with
`digitalmodel.data_systems.pipelay_cases.load_pipelay_installation`; expand them
into solver-neutral case specs with `pipelay_cases.base_case_spec` and
`pipelay_cases.expand_matrix`. Related analysis work:
[`docs/domains/pipeline-installation/`](../../docs/domains/pipeline-installation/).

| Row | Stinger | Water depth (m) | OD (mm) | Wall (mm) | Stinger radius (m) | Tensioner set tension (kN) | Line length (m) |
|---|---|---|---|---|---|---|---|
| `e01-simple-stinger` | simple geometry, rigid | 100 | 250 | 15.000 | 150 | not established | 595.000 |
| `e02-hinged-stinger-piggyback` | rigid, hinged | 100 | 300 | 20.000 | 124 | 480 | 620.000 |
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
13 support positions on the vessel (`explicit_support_count`). Seven give a
151 m circle through the support origins. The model states no path radius.
Its pipe, line and sea state equal the simple-geometry row. The
tension is the sum of the specified tensions, in the example's final stage, of
every winch connected to `Pipe` (E02: 2 x 240 kN = 480 kN, from `Pipe
Tensioner1` and `Pipe Tensioner2`; the 200 kN `Cable Tensioner` acts on the
cable and is left out; E03: one winch, 150 kN). It is a set point, not a
tensioner capacity.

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

Every row holds its source vessel (`vessel`: vessel type length, Draught1 mass,
the diagonal of its inertia tensor, centre of mass, initial position and
orientation). `pipelay_cases.slay_vessel` writes it as the generator's `Vessel`
block. The [OrcaFlex vessel type length](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Vesseltypes%2CStructure.htm)
is the length between perpendiculars. The generator uses this 103 m value as
an assumed `loa` to preserve scaling. Actual length overall is not established.
The source vessel type holds no beam or draft, so the caller gives both.
The source RAOs and vessel motion settings are not carried.

Every row holds the source `Pipe` line sections (`line_sections`: line type,
length, and target segment length or, for a tensioner slider, a segment count);
the loader checks that they sum to `line_length_m`. `pipelay_cases.slay_pipeline`
writes them, with the pipe, as the generator's `Pipeline` block. The generator
needs a steel grade from its material table and a corrosion coating thicker than
0 m; no source gives a grade and every source pipe is uncoated, so both are
caller assumptions and the written pipe is not the source pipe. E02 and E03
start with a slider section of their own line type, which the generator would
give the pipe's properties, so their pipeline blocks are not written.

Every row holds the source support types (`support_types`, from
`SupportTypes` in `01_general.yml`): name, geometry, diameter and the
geometry's lengths and angle, in m and deg as the source gives them.

| Row | Support types (geometry: diameter; lengths; angle) |
|---|---|
| `e01-simple-stinger` | U Support Single Section (U: 0.40 m; horizontal 2 m, vertical 1 m) |
| `e01-explicit-stinger` | the same U type; Flat Support 1m and Flat Support 2m (flat: 0.40 m; 1 m and 2 m) |
| `e02-hinged-stinger-piggyback` | Support Type1 (V: 0.35 m; length 1 m; 25 deg) |
| `e03-detailed-hinged-stinger` | Vee Support (V: 0.50 m; length 2 m; 30 deg); U Support (U: 0.50 m; horizontal 3 m, vertical 2 m) |
| `e04-articulated-stinger` | Support Type1 (V: 0.20 m; length 1 m; 30 deg) |

Table 2. Support types of each row. The loader refuses duplicate names and a
support path that names a type the row lacks. Each type also records the source
`NormalStiffness` and `ShearStiffness` unconverted
(`normal_stiffness_model_units`, `shear_stiffness_model_units`): 10e3 and 100
in the E01 rows, 1000 and 100 in E02, E03 and E04. The source uses UnitsSystem
SI, as the generator does, so the numbers carry over unchanged; their
per-length or per-contact basis is not established in this repository.
`support_type_blocks` gives a row's types as `equipment.support_types` entries,
and `slay_stinger` returns those of its rollers; the generator then writes each
type's U, V or flat geometry, diameter and source stiffness.

The E02 and E03 rows also hold the line type of their tensioner slider section
(`slider_line_types`, from `05_line_types.yml`): an OrcaFlex General-category
line type, converted from te and kN to kg and N. `pipelay_cases.slider_line_types`
returns it. The loader checks that each section given by a segment count names
a slider line type of its row, and that each slider line type has a section.

| Row | Slider | OD, ID (m) | Mass (kg/m) | EI (N·m²) | EA (N) | GJ (N·m²) |
|---|---|---|---|---|---|---|
| `e02-hinged-stinger-piggyback` | Laypipe Slider | 0.30, 0.26 | 138.0 | 3.674e7 | 1.0e3 | 2.841e7 |
| `e03-detailed-hinged-stinger` | Pipe Slider | 0.25, 0.22 | 86.93 | 1.627e7 | 1.0e2 | 1.259e7 |

Table 3. Slider line types in `data.json`, rounded here; `data.json` holds the
source values. Both have normal and axial drag coefficients 1.2 and 0.008,
normal and axial added-mass coefficients 1 and 0, seabed lateral friction 0.5
and Poisson ratio 0.293. The source leaves the y entries of EI, Ca and Cd blank.

## E01 worked geometry checks

Use `structure.explicit_support_arc.radius_m` in the neutral E01 explicit case
for the circle through the support origins. Keep `stinger.radius_m` unset.
The explicit path radius would be 150 m **if** the simple model's 1 m outward
offset were assumed. The explicit model gives no such offset.

Both checks use Orcina E01, OrcaFlex 11.5e, modular conversion dated
2026-01-18, `includes/06_vessels.yml`, Vessel1 (see `sources.yml`).

1. **Explicit geometry, Supports 5–11.** In Stinger Supports Origin, six U
   supports and one flat support lie at y = 0. Exclude four vessel supports
   and two side guides at y = ±1 m. The end chord is 71.78619319 m. With
   tangent supports assumed, the angle change is 32.08563653° − 4.58366236°
   = 27.50197417°. The radius is 71.78619319 / (2 sin(27.50197417° / 2))
   = 151.000000 m. Each station gives a centre (x − R sin θ, z − R cos θ)
   within 0.000001 m of the first. This tolerance is assumed for rounding.
   As a position-only check, stations 5, 8 and 11 form a triangle with sides
   36.15308660, 36.15308661 and 71.78619319 m and area 155.34409438 m².
   The product of the sides divided by four times the area gives 151.000000 m.
2. **Simple geometry, SupportPath sections and supports.** The 150 m bend
   plus the 1 m normal offset gives the same 151 m circle. At 104 m along
   the path, pitch is (104 − 20) / 150 = 0.56 rad = 32.08563653°, matching
   explicit support 11. The generator writes heading 180° in vessel axes
   and uses the original pitch before correcting the station for the vertical
   offset. The level firing line keeps zero pitch. The seven curved stations
   agree with the explicit example within 0.0005 m per coordinate and
   0.00000001° in pitch, allowing for reported precision.

Run `python -m pytest tests/data_systems/test_pipelay_e01_arc_7300.py`.
These checks cover geometry only. Contact forces and statics are not established.

Not established: tensioner capacity, ramp angle, path radius of the
explicit-geometry E01, frame-built E03 and articulated E04 stingers, pipe steel grade and SMYS, J-lay and reel-lay rows,
and published field lay-vessel data. Study axes passed to the generator are the
caller's and are recorded in each case's `parameters`.
