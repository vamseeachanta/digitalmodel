# OrcaFlex native YAML reverse proof plan (#1791)

The offline check asks whether the generated model still carries the selected
inputs from each generic `spec.yml`. It covers PLET-to-PLEM, A01 lazy wave
and A01 steep wave. It assigns no new [equivalence level](SEMANTIC_EQUIVALENCE_CLAIM_BOUNDARY.md).

## Reader inventory and ownership

Paths below are relative to `src/digitalmodel/solvers/orcaflex/`.

| Reader | Responsibility |
|---|---|
| `yaml_utils.OrcaFlexLoader` | Load native YAML safely, distinguishing a blank field from the explicit `~` default. |
| `format_converter.ModularToSingleConverter` | Compose general modular layouts for conversion. Missing files can produce warnings and repeated lists concatenate. Either behavior can hide input loss in this check. |
| `format_converter.ModularToSpecConverter` and `SingleToSpecConverter` | Offer best-effort extraction with coverage reports and unmapped sections. They omit most object data. |
| `modular_generator.extractor.MonolithicExtractor` | Own the native-to-generic mapping for environment, simulation, objects, variable data and singleton sections. |
| `modular_generator.extractor.GeneratedModelExtractor` | Read the generator's flat master, reuse that mapping and resolve ordered line section references. Compact tables share `yaml_utils.read_compound_table` with `modular_generator.riser_conversion`. |

The separate `digitalmodel.marine_ops.marine_analysis.parsers.OrcaFlexYMLParser`
reads vessel displacement RAOs. The three fixtures contain multiple lines,
outside the single-line upgrade supported by
`modular_generator.riser_conversion.extract_riser`.

## Extraction contract

```python
from pathlib import Path

from digitalmodel.solvers.orcaflex.modular_generator.extractor import GeneratedModelExtractor
from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec

native = GeneratedModelExtractor(Path("master.yml"))
recovered = ProjectInputSpec.model_validate(native.extract())
```

Read only the master’s ordered `- includefile` entries directly under
`includes/`. Neither a glob nor `inputs/parameters.yml` determines the model.
Later `General` properties override earlier ones. Each other section must
have a single source. A missing file, unsupported top-level section or
absent stage durations, constant time step, density or depth fails extraction.
Both `WaterDepth` and `SeabedOriginDepth` map to `environment.water.depth`.
`simulation.time_step` records `ImplicitConstantTimeStep`. On the jumper,
the later `General` override turns on variable stepping. The active maximum
is preserved separately in `generic.general_properties` under
`ImplicitVariableMaxTimeStep`.

The result uses the generic track. Each line keeps its complete native tables
in `properties`. Its derived `line_type_refs` has one name per section, in
order, including repeats. A compact header identifies columns by name.
The steep-wave bend stiffeners instead use `Sections` mappings, where a
section can omit `Length`. Each reference must resolve to a unique line type.

## Test sequence and pass criteria

[The regression suite](../../../tests/solvers/orcaflex/modular_generator/test_generated_extractor.py)
uses the following test-first sequence.

1. Exercise master order with synthetic inputs and an unreferenced file.
   Reject missing inputs, binary paths, ambiguous sections, duplicate line
   or type names and dangling references.
2. Validate each source spec, generate from a deep copy, then reparse
   `master.yml` into a fresh `ProjectInputSpec`. The unchanged original is
   the reference. Compare parsed values exactly in the fixtures' SI units.
   Match named lines and line types by name. Keep section, end, wave train,
   current profile and stage order.
3. Compare water depth and density, seabed slope and stiffness, wave type,
   height, period and direction, current speed, direction and profile,
   wind speed and direction, stages, time step and retained General controls.
   Check all three native current columns because the typed profile only
   stores depth and factor. These fixtures have zero rotation.
4. Compare line types, variable data, line properties, constraints, clumps,
   stiffeners and line contact data. Resolve both lines in each contact pair.

| Source under this directory | Distinguishing inputs |
|---|---|
| [PLET-to-PLEM](jumper/plet_to_plem/spec.yml) | Coating variants, connector mass, pre-bend rows, crane constraint and active variable step maximum |
| [Lazy wave](library/model_library/a01_lazy_wave_riser/spec.yml) | Distributed and discrete float arrangements, drag reference and attachments |
| [Steep wave](library/model_library/a01_steep_wave_riser/spec.yml) | Steel root and cone sections, stiffener definitions and both contact relationships |

Run the proof from the repository root.

```sh
uv run --no-project --python 3.11 --no-sources --with 'wkhtmltopdf==0.2' --with-editable '.[test]' python -m pytest tests/solvers/orcaflex/modular_generator/test_generated_extractor.py
```

## Deliberate exclusions

- Compare decoded values, ignoring comments, mapping order and formatting
  that preserves those values. Equal integer and floating-point values
  compare alike. The master filename supplies new metadata. The jumper's
  raw wave name `Wave1` differs from the schema display default `Wave 1`.
- The generator omits seven view and shading keys and the dormant
  `ApplySeabedContactLoadsAtCentreline` flag. The test permits that missing
  line flag only where the source value was false or absent. See the
  [omission taxonomy](SEMANTIC_DIFF_TAXONOMY.md#c3-known-intentional-omission-intentional_omission).
- Extra raw environment defaults such as sea temperature and wave time
  origin are outside the comparison. No agreement with vendor defaults
  is assumed. Fields beyond the listed subset, including vessel RAOs and
  browser groups, need separate evidence.
- This path accepts YAML only. Binary `.sim` and `.dat` work requires
  OrcFxAPI on a licensed machine. Native loading, statics, dynamics
  and comparison of solver results remain separate checks.
