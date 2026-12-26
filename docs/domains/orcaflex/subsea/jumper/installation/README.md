# Jumper installation input

The domain specification is converted to `ProjectInputSpec`, emitted as a
modular YAML model, and checked by the repository's solver-free validators.
The retained inputs in `generated/jumper-a` and `generated/jumper-b` each contain
27 line sections. No solver run was made; solver loadability and installation
performance are not established by these checks.

## Revision history

| Revision | Date | Change and reason |
| --- | --- | --- |
| 0 | 2026-10-14 | Retain generated inputs and document generation and validation so the specification-to-input path can be reproduced. |
| 1 | 2026-12-20 | `inputs/parameters.yml` names the regular-wave period `period` instead of `tp` (#4954); the value and the model files are unchanged. |

Table 1. Revision history.

## Generation

Select an existing domain specification as `SPEC`, and a destination outside the
checkout as `OUTPUT`. The existing source specifications remain unchanged.

```bash
PYTHONPATH=src uv run --no-sources python -m \
  digitalmodel.marine_ops.installation.jumper_input \
  generate "$SPEC" "$OUTPUT" --name jumper-a
```

`build_modular_spec` uses the existing jumper calculations to construct line
types, section rows, an assumed M-profile, water and metocean properties, and
simulation controls. `generate_input` replaces descriptive source identifiers
with the supplied neutral name, validates `ProjectInputSpec`, then calls
`ModularModelGenerator.from_spec`. Numerical settings are preserved.

The generated files are `master.yml`, `inputs/parameters.yml`, and
`includes/01_general.yml`, `includes/03_environment.yml`, and
`includes/20_generic_objects.yml`. The two retained models correspond to the
first and second source specifications in lexicographic path order. Their
current section geometry is identical; environmental inputs differ. The
integration test compares regenerated and retained YAML values for both models.

## Validation

```bash
PYTHONPATH=src uv run --no-sources python -m \
  digitalmodel.marine_ops.installation.jumper_input \
  validate docs/domains/orcaflex/subsea/jumper/installation/generated/jumper-a

PYTHONPATH=src uv run --no-sources python -m \
  digitalmodel.marine_ops.installation.jumper_input \
  validate docs/domains/orcaflex/subsea/jumper/installation/generated/jumper-b
```

Each command reports `PASS: repository solver-free input validation; no solver
run` when the checks pass. Generation runs the same checks automatically.
Validation requires parseable master and include YAML, existing includes within
the model directory, a parameters file, no collection collisions, and no
cross-object reference errors. Warnings from the existing format validator do
not establish solver acceptance.

```bash
PYTHONPATH=src uv run --no-sources python -m pytest \
  tests/solvers/orcaflex/modular_generator/test_jumper_input.py \
  -q -rA -p no:cacheprovider --basetemp="$TEST_TEMP"
```

Set `TEST_TEMP` to a dedicated test output directory. The integration test
requires 27 positive-length sections with resolved line types, complete include
references, and matching retained inputs. Fresh subprocesses fail if the solver
binding is imported or looked up, even if an optional import catches the error.
Negative tests reject missing includes, invalid format and escaping include
paths.

## Basis and limits

Existing repository data is used as **assumed, based on previous experience**.
The M-profile orientation, hub clearance, equivalent coating and mesh settings
retain the existing converter's assumptions. Source provenance requires
maintainer confirmation; these inputs are not qualified engineering results.
Vessel and crane dynamics, lift, splash-zone, lowering and landing results
require later analysis. No licensed solver or licence check is invoked by these
commands.

## Conversion basis and lift input

The canonical domain specs live under
`docs/domains/orcaflex/subsea/jumper/installation/`. Conversion is pure YAML
emission. Licensed `.dat` generation and load verification belong to #604.
The two retained specs list crane radii and capacities. Vessel position, motion
and lift attachment coordinates are not established by those entries. Without
a `lift` block both connections stay fixed in the global frame.

For a separate lift snapshot, add this synthetic block at the top level of
either domain spec. All dimensions are in metres and angles in degrees.

```yaml
lift:
  vessel_type: {name: Test hull, length: 80}
  vessel:
    name: Lift vessel
    vessel_type: Test hull
    initial_position: [10, 20, 1]
    properties:
      Orientation: [0, 0, 90]
      PrimaryMotion: None
  end_a_m: [2, 3, 8]
```

The vessel and its matching type follow the generic generator schema. Native
properties, including any supplied motion data, pass through to the includes.
The lift assumes rigid support at both ends in a level vessel frame.
End A is the supplied pick point. End B follows by adding the profile's
end-to-end displacement. The initial heading rotates the spline into global
axes before translation by the vessel position. In the example the quarter
turn maps (2, 3, 8) to (−3, 2, 8), placing End A at (7, 22, 9).
There is no inferred hook height, sling compliance, dynamic release or RAO.
A stage change requires a separate input.

| Conversion | Basis and limits |
| --- | --- |
| M-profile | Walk A up, B across, C down, D across, E up, F across and G down in the local X-Z plane. Vertical connectors and six quarter turns use the calculated straight lengths and bend radius. Orientation is assumed pending drawing checks in #480 and #481. |
| Fixed hub | End A lies 5 m above the seabed by assumption. The lift uses only relative profile offsets. |
| Coating | The uniform annulus extends from pipe OD to kit hydrodynamic OD. Insulation and kit mass per length divided by annulus area gives its density. This approximation replaces arc-dependent buoyancy and strake data. |
| Line coefficients | The existing extracted jumper line types supply normal drag 2.4 coated and 3.6 with kit, axial drag 0.008, normal added mass 1.0 and Poisson ratio 0.293. Applicability to other hardware is not established. |
| Contents | Zero contents density approximates an air-filled lift with negligible contents mass. |
| Discretisation | The converter assumes a 0.5 m target segment length, a 0.1 s step and 10 s and 60 s stages. Explicit simulation settings override the time defaults. Convergence is not established. |

Table 2. Inputs and assumptions in `jumper_to_modular_spec.build_modular_spec`.
