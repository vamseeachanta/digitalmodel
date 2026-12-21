---
name: diffraction-spec-converter
description: Convert a DiffractionSpec YAML to AQWA or OrcaWave input decks, prepare a panel mesh, or import a legacy AQWA DAT deck or OrcaWave YAML project into a candidate spec.
---

# Diffraction spec converter

Use the repository's Python environment from the repository root. These operations
prepare files offline. Solver acceptance and hydrodynamic results remain
**not established** until independently verified.

## Generate solver inputs

Keep relative mesh paths beside the spec. Use a fresh output directory.
The public five-panel box exercises both writers.

```sh
diffraction validate-spec examples/hydrodynamics/diffraction/unit_box_rao/spec.yml
diffraction convert-spec examples/hydrodynamics/diffraction/unit_box_rao/spec.yml --solver all --format single --output decks
```

Stop on validation failure. Report quality warnings alongside the emitted paths.
The example has four open edges and very few panels. Keep the OrcaWave mesh
and reports with its project. For one backend, replace `all` with `aqwa` or
`orcawave` and use the output path printed by the command.

For a standalone panel mesh, use
`MeshPipeline` from `digitalmodel.hydrodynamics.diffraction.mesh_pipeline`.
Call `pipeline = MeshPipeline()`, inspect `pipeline.validate(pipeline.load(mesh_path))`,
then call `pipeline.prepare_for_solver(mesh_path, "orcawave", output_dir)`
with Python `Path` objects. A panel mesh alone lacks the deck's analysis settings.

## Import a legacy model

Pick the parser by the originating solver. Use a complete input deck or project.
Keep the source unchanged and write a fresh candidate. The example imports
both outputs above, each into its own directory.

```python
from pathlib import Path
from digitalmodel.hydrodynamics.diffraction.reverse_parsers import (
    AQWAInputParser, OrcaWaveInputParser,
)

for parser, source in (
    (AQWAInputParser(), Path("decks/aqwa/canonical_example.dat")),
    (OrcaWaveInputParser(), Path("decks/orcawave/UnitBoxRAO.yml")),
):
    candidate = source.with_name("imported.yml")
    if candidate.exists():
        raise FileExistsError(candidate)
    parser.parse(source).to_yaml(candidate)
```

AQWA import supports a single body and supplies a placeholder `mesh.gdf`.
Restore the verified mesh reference, format and symmetry before reuse. For the
box, copy the original `unit_box.gdf` beside the AQWA candidate and set
`vessel.geometry.mesh_file` to `unit_box.gdf` and `mesh_format` to `gdf`.
OrcaWave import supports multiple bodies. Check each relative mesh path.

Compare units, axes, inertia origin, centre of gravity, depth, frequencies and
headings against the source. Period conversion can round or reorder frequencies.
AQWA may add headings at 0° and 180°. Record missing source values as
`not established` in the review and stop if required data are missing.
Run `diffraction validate-spec` on the reviewed candidate before regenerating
into a new directory.
