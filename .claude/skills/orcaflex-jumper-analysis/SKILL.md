---
name: orcaflex-jumper-analysis
description: Select sanitized jumper-library installation cases, inspect their environmental inputs and resonance dependencies, and prepare parametric YAML with the existing OrcaFlex format converter. Use for library navigation and input preparation; native response analysis requires separate qualification.
---

# Jumper library analysis preparation

Use `docs/domains/orcaflex/jumper/` to select an installation configuration and
prepare inputs without loading a solver. The environmental values below are
recorded inputs, not demonstrated operating limits. No response or design
acceptance is established by converting YAML.

## Revision history

| Revision | Date | What changed and why |
| --- | --- | --- |
| 1 | 2026-10-20 | Describe the inspected groups and executable preparation workflow to make the library discoverable. |

## Select a configuration

All paths in this section are relative to `docs/domains/orcaflex/jumper/`.
Quantities use the SI units declared by the native `General.UnitsSystem` fields:
length in metres, time in seconds, direction in degrees and speed in metres per
second. Source references identify YAML fields rather than infer conditions from
case filenames. Inspect `BaseFile` before treating any override as a model.

### `manifold_to_plet/spec.yml`

Rigid, prebent jumper represented by `Lines.JumperLine`, with free ends,
connectors, lifting slings and crane wires. `PreBendSpecifiedBy: Curvature` and
the section table define bends and coated, buoyant and straked line variants.
This is a suspended installation configuration; the contents do not establish an
M-shape, lazy-S or steep-S flexible-jumper family.

- `manifold_to_plet/monolithic/DZ_AHCoff.yml`: seabed depth 1996 m;
  Dean stream regular wave H=2 m, T=8 s, direction 180 degrees;
  stages [10, 10, 1] s. Source: `Environment.SeabedOriginDepth`,
  `Environment.WaveTrains`, `General.StageDuration`.
- `manifold_to_plet/monolithic/SZ.yml`: the same seabed depth;
  JONSWAP Hs=1.5 m, Tz=8 s, gamma=1.5, direction 180 degrees;
  stages [10, 300] s. Source: the same fields, including `WaveHs`, `WaveTz`
  and `WaveGamma`. These splash-zone and deep-zone cases change suspension
  position, not seabed depth.
- Both native environments declare zero reference current and wind speed
  (`RefCurrentSpeed`, `WindSpeed`). The spec is extracted from the deep case;
  it does not contain a sweep of the splash case.

### `plet_to_plem/spec.yml`

The same rigid-jumper modelling approach, with different section lengths,
prebend sequence, rigging lengths and end coordinates. Select this group by its
own `JumperLine` section and connection tables; do not exchange geometry with
`manifold_to_plet` merely because the environments agree.

`plet_to_plem/monolithic/DZ_AHCoff.yml` and
`plet_to_plem/monolithic/SZ.yml` declare the same respective depth, regular-wave
and spectral-wave inputs, stage durations, zero current and zero wind as above.
Sources: each model's `Environment` and `General` sections. The spec carries the
deep-case jumper line geometry and is suitable for the preparation example below.

### `sut_mm/spec.yml`

This group contains suspended-body installation models: native `SUT.yml` models
the assembly as a free lumped `6DBuoy` lifted by crane wires and slings; `PLET.yml`
is a different lifted assembly. They do not declare a flexible jumper line
configuration. Sources: `sut_mm/monolithic/SUT.yml` and
`sut_mm/monolithic/PLET.yml`, `6DBuoys` and `Lines`.

- Full `sut_mm/monolithic/SZ.yml` declares seabed depth 2000 m and
  JONSWAP Hs=7 m, Tz=8 s, gamma=1, direction 180 degrees, zero reference
  current and zero wind. Sources: `Environment.SeabedOriginDepth` and
  `Environment.WaveTrains`, `RefCurrentSpeed`, `WindSpeed`.
- The seed overrides contain two sets of twenty cases: Hs=2.25 m or 2.5 m,
  Tp=9 s, gamma=1.5, direction 165 degrees. Sources: the `Environment`
  fields inside `sut_mm/monolithic/1_SZ_2.25mHs_9s_165deg_Seed_1.yml`
  and its sibling `*_Seed_*.yml` files. Each declares `BaseFile: SZ.dat`;
  that binary base is absent here. The seed suffix is a case index, not the
  actual `WaveSeed`. Do not assume that `SZ.yml` is an equivalent replacement.
- Other explicit overrides include Hs=0.5 m and 1.25 m at direction 210 degrees
  (`sut_mm/monolithic/SZ_VA.yml`, `sut_mm/monolithic/SZ_QA.yml`, nested
  `Environment.WaveTrains.Wave1`); their base is also absent. Preserve `WaveTz`
  as stored rather than substituting Tp. Full `SUT.yml`, `PLET.yml` and
  `sut_mm/monolithic/after_static_edits.yml` declare zero-height Dean stream
  waves at direction 165 degrees, with period 8 s and water depth 2000 m.
- The extracted spec has `generic: {}` and `simulation: {}`. Its depth is 100 m
  and the seed-case wave fields are only in `environment.raw_properties`.
  Source: `sut_mm/spec.yml`. These are extraction gaps, not a complete
  installation model or the group's operating envelope. Require geometry,
  correct environment and simulation inputs before parametric generation.

### `sut_mm/resonance/spec.yml`

Use this group to inspect suspension-length and attitude variants before a
qualified resonance study. The extracted spec comes from
`sut_mm/resonance/monolithic/iv01_type-Rev2.yml`: a base with line types and
vessel data but no suspended assembly lines. Its seabed depth is 100 m, regular
Dean stream H=7 m, T=8 s and direction 180 degrees, stages [8, 16] s.
Sources: the native `Environment`, `General`, and absence of `Lines`; these
base values do not describe the entire resonance campaign.

The properties overrides declare water depth 2000 m and JONSWAP Hs=1.25 m,
gamma=1.5 and direction 210 degrees, plus suspended-body and rigging edits.
Source: `sut_mm/resonance/monolithic/SUT_MM_DZ_30deg_properties.yml`,
`Environment`, `6DBuoys`, `Lines`; the corresponding `SUT_MM_DZ_00deg_properties.yml`
also contains attitude edits. Read `InitialAttitude` and `InitialZ` directly:
case labels are not verified attitudes or water depths.

The depth-labelled cases set body `InitialZ` from -200 m to -1990 m and edit
crane-wire sections; they vary suspension position within the declared water
column. Sources: `sut_mm/resonance/monolithic/SUT_DZ_30deg_200m.yml`,
`sut_mm/resonance/monolithic/SUT_DZ_30deg_1990m.yml` and their siblings.
The zero-degree branch additionally inherits
`sut_mm/resonance/monolithic/SUT_DZ_00deg_1990m_properties.yml`, which introduces
regular H=0.001 m, T=9 s forcing and an external controller.

Resolve the entire `BaseFile` chain and external function dependencies first.
The properties files reference an absent binary base; the available similarly
named YAML is not a proven substitute. In-air and template cases are present
but do not establish natural periods. Suspension length, attitude, stiffness
and controller behaviour must be qualified before comparing natural periods
with excitation. Resonance, amplification, allowable tension, stress, bend
radius and fatigue remain **NOT_EVALUATED** without native results, sourced
acceptance criteria and the resolved input chain.

## Worked preparation and parametric inputs

Run from the repository root with the repository Python dependencies installed
(including PyYAML, Pydantic, Loguru, NumPy and SciPy in the current import chain).
Set `OUTPUT_DIR` to a writable directory outside the repository. The code uses
only the existing YAML converter and modular generator. It does not execute
embedded scripts or external functions.

Inputs are the named `plet_to_plem` deep model and its extracted spec. A second
case borrows the splash model's Hs value only as a numerical regular-wave
height for demonstrating parameter preparation; it does not reproduce a
spectral sea or establish that the combination is an operating case.

```python
import copy
import os
from pathlib import Path
import subprocess
import sys

import yaml

from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator

library = Path("docs/domains/orcaflex/jumper")
output = Path(os.environ["OUTPUT_DIR"])
output.mkdir(parents=True, exist_ok=True)


def convert(*args):
    subprocess.run(
        [sys.executable, "-m", "digitalmodel.solvers.orcaflex.format_converter", *map(str, args)],
        check=True,
    )


# Source: named native DZ_AHCoff.yml, Environment and Lines (repository edition).
convert("single2modular", library / "plet_to_plem/monolithic/DZ_AHCoff.yml",
        "-o", output / "named_model")
with (library / "plet_to_plem/spec.yml").open() as stream:
    baseline = yaml.safe_load(stream)
with (library / "plet_to_plem/monolithic/SZ.yml").open(encoding="utf-8-sig") as stream:
    splash = yaml.safe_load(stream)

# Source: spec generic.lines StaticsStep1. Rigging node tables are native
# starting guesses; JumperLine, the payload, stays under the shape screen.
guesses = [line["name"] for line in baseline["generic"]["lines"]
           if line["properties"].get("StaticsStep1") == "User specified"
           and line["name"] != "JumperLine"]

# Source: spec environment.waves.height and native SZ WaveTrains.WaveHs.
heights = {"baseline": baseline["environment"]["waves"]["height"],
           "height_case": splash["Environment"]["WaveTrains"][0]["WaveHs"]}
for name, height in heights.items():
    case = copy.deepcopy(baseline)
    case["environment"]["waves"]["height"] = height
    case["environment"]["raw_properties"]["WaveTrains"][0]["WaveHeight"] = height
    folder = output / name
    folder.mkdir(exist_ok=True)
    spec_path = folder / "spec.yml"
    spec_path.write_text(yaml.safe_dump(case, sort_keys=False))
    ModularModelGenerator(spec_path).generate(folder / "modular",
                                              starting_guess_lines=guesses)
    convert("modular2single", folder / "modular/master.yml", "-o", folder / "model.yml")
print("Preparation complete")
```

Use `PYTHONPATH=src python` to execute the block in an uninstalled source checkout.
`ModularModelGenerator` validates `ProjectInputSpec` and the generated includes.
The rigging lines (crane wires, slings, connectors) carry node tables copied
from a native static state, so they fail the offline starting-shape arc-length
screen; `starting_guess_lines` logs those findings as warnings and leaves
native statics to settle them (#6574). Every other check still applies, and
`JumperLine` is not named, so its shape is still screened. The CLI
`python -m digitalmodel.solvers.orcaflex.format_converter spec2modular SPEC -o OUTPUT`
names no starting guesses, so it stops on these library specs.
Retain validation failures and warnings; repair missing input data rather than
suppressing validation.

Expected answer: `named_model/master.yml`, and each case's `spec.yml`,
`modular/master.yml`, `modular/inputs/parameters.yml`, includes and `model.yml`.
For these Dean stream cases, the generator writes regular-wave H (m) as `hs`
and T (s) as `tp` in `parameters.yml`. Use `Environment.WaveTrains` to
interpret these aliases.
The generated cases retain water depth 1996 m, regular wave period 8 s and
`JumperLine`; their regular wave heights are 2 m and 1.5 m respectively.
Source: the input fields cited above. Total stages are 10 + 10 + 1 = 21 s,
by direct addition of the spec's `simulation.stages`. This is an input-preparation
answer; no solved tension, stress or operability result is implied.

For other parametric cases, copy a complete spec, record the source revision
and explicit input basis, and change the corresponding structured fields.
Keep any duplicated `raw_properties` fields consistent. Read generated
`Environment.WaveTrains` to preserve the distinction between H and Hs and
between T, Tp and Tz. Geometry changes require coordinated section, connection,
attachment and rigging edits, followed by generation validation.

## Verification and boundaries

Run `PYTHONPATH=src python -m pytest tests/docs/test_jumper_analysis_skill.py`.
The tests execute the block above and check fields against native YAML inputs.
Sources for converter behaviour are
`src/digitalmodel/solvers/orcaflex/format_converter/{cli,spec_to_modular}.py`,
`src/digitalmodel/solvers/orcaflex/modular_generator/__init__.py` and
`src/digitalmodel/solvers/orcaflex/modular_generator/builders/environment_builder.py`.

Before release, verify the final outgoing report or bundle under the owner-approved
final-report verification procedure: audience and destination, exact artifact set,
identifier decision, rights and qualification, secret checks, reviewer and verdict.
Retain only sanitized source references; do not recover original provenance.

Conversion-fidelity qualification remains separate (#2014). Native solver
execution and response acceptance require resolved dependencies, an analysis
basis and criteria supplied by the maintainer. This skill supplies neither
licensed standard values nor assumed engineering limits.
