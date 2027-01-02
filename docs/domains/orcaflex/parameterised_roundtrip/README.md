# Parameterised OrcaFlex model round trip

Issue #2078, phases 2 and 3. The generator is
`src/digitalmodel/solvers/orcaflex/parameterised_model.py`. It reads OrcaFlex
text models (`.yml`) only and needs no OrcaFlex licence.

## What the round trip claims

A model is split into a **spec** and a **base model**. The spec is a named set of
parameters for environment (with wave trains and currents), line types, vessels,
wing types, expansion tables, Morison element types, 6D buoys, 3D buoys and lines.
The base model is the parsed source file. It
holds everything the spec does not, and the keys it holds are reported as the **residual**.

For each model, four checks are recorded:

| Check | Meaning |
| --- | --- |
| `model_to_model` | spec written back into the base equals the parsed source |
| `text_model_to_model` | the same, after dumping to YAML text and parsing again |
| `spec_to_spec` | Change every editable number, write the model to text and extract the spec again. It must equal the edited spec. |
| `residual_preserved` | after that edit, every value outside the spec equals the source |

Round-trip checks recorded per model in `roundtrip.jsonl`.

Equality is of parsed values, not of text. Comments and number spelling can
differ. `Yes`, `No`, `On` and `Off` stay as text, so OrcaFlex enumerations are
unchanged. No OrcaFlex load, statics or dynamics run is part of these checks; a
model that round-trips here is not shown to load in OrcaFlex.

## Result, 2027-01-01

508 text models under `docs/domains/orcaflex/` and `docs/benchmarks/` hold
top-level `Environment` and `Lines` sections. All 508 pass the four checks. 417
are self-contained; 91 refer to a `BaseFile` or `IncludeFile` that is not
resolved, so their spec holds only the values set in the file itself.

| Object type | Objects | Keys | Keys in spec | Coverage |
| --- | ---: | ---: | ---: | ---: |
| Environment | 508 | 18,937 | 11,738 | 62.0 % |
| Environment wave trains | 495 | 3,768 | 3,473 | 92.2 % |
| Environment currents | 145 | 1,433 | 1,279 | 89.3 % |
| Line types | 4,340 | 133,374 | 96,157 | 72.1 % |
| Vessels | 466 | 9,622 | 3,526 | 36.6 % |
| Wing types | 433 | 7,349 | 1,732 | 23.6 % |
| Expansion tables | 6 | 18 | 6 | 33.3 % |
| Morison element types | 26 | 203 | 52 | 25.6 % |
| 6D buoys | 2,656 | 79,532 | 56,609 | 71.2 % |
| 3D buoys | 613 | 8,975 | 8,460 | 94.3 % |
| Lines | 6,720 | 378,889 | 131,562 | 34.7 % |

Key-level coverage by object type. A key is one property of one object; each
column of a compound table counts as one key. The residual keys and their
counts are listed under `coverage_by_type` in `summary.json`.

For 6D buoys, the spec holds placement, mass, inertia, volume, damping, drag
and added-mass properties. Wire-frame drawing tables, slam data, stacked-buoy
cylinders, wings, supports and applied loads stay in the residual.

For 3D buoys, the spec holds placement, mass, volume, contact, drag and
added-mass properties. The older template spelling (`DragAreaX`, `DragAreaY`,
`DragAreaZ`, `DragCoefficient`, `AddedMassCoefficient`) is read too; `Cd` and
`DragCoefficient` share the spec name `drag_coefficient`, and `Ca` and
`AddedMassCoefficient` share `added_mass_coefficient`, so an object that
carries both spellings is refused. Pen, visibility, label colour, `Locked`,
`CharacteristicLength` and `CharacteristicForce` stay in the residual.

For wave trains, the spec also holds the spectrum discretisation:
`spectrum_min_rel_frequency` and `spectrum_max_rel_frequency` (multiples of
the spectral peak frequency) and `spectrum_max_component_frequency_range`.
Each must be a finite real above zero; the component frequency range may
also be `~`, which Orcina defines as "not limited". Zero, negative values,
NaN, infinity, booleans, complex values, dates, durations, masked values and
text other than an exponent token are refused, in the base and in the spec.
Orcina's page does not state the sign rule; "above zero" is assumed from the
meaning of the three values. Whether the minimum lies below the maximum is
not checked.

For wing types, `wing_types[name].coefficients` holds rows of finite real
`angle`, `lift`, `drag` and `moment` values. All four columns must be present
for extraction. Incomplete headers, extra columns, unsteady aerodynamics
settings and drawing properties stay in the residual. Applying a saved spec
checks every base row, including rows that a shorter spec would remove.
Extraction and application both refuse missing or invalid coefficient values
and cells beyond the header. Rows can be added or removed when the header
has no residual columns. Unchanged exponent tokens retain their spelling
when the YAML parser reads them as text.

For expansion tables, `expansion_tables[name].factors` holds one finite real
`factor` per row in base order. Temperature and pressure stay in the residual.
Each saved row also records its `temperature` and `pressure` (a finite real
or `N/A`) as a read-only check. A saved spec whose rows no longer match the
base grid point by point, for example after the base rows were reordered, is
refused rather than assigning factors to other grid points.
Each axis must contain finite reals throughout or `N/A` throughout. A header
missing any of these three columns stays wholly in the residual. Edits keep
the grid and row count fixed. These checks do not establish grid completeness
or physical validity.

For Morison element types, `morison_element_types[name]` holds
`normal_drag_diameter` and `normal_hydrodynamic_diameter` when present.
Both accept finite nonnegative real values, including zero. Editing one
type leaves the others unchanged even if they share a properties dictionary
in the base. Unchanged exponent tokens retain their spelling when the YAML
parser reads them as text.
Axial diameters, coefficient vectors and drawing settings stay in the residual.
OrcaFlex reads an axial diameter of `~` as "use the normal value", and the L02
and L03 examples set both axial diameters that way, so there an edited normal
diameter also changes the effective axial diameter.

Object types outside the spec (shapes, constraints, links,
vessel types, winches, clump types, variable data and others) are counted
under `out_of_scope_objects` in `summary.json`. They are carried by the base
model and are not parameterised.

## Refusals

The extractor refuses, rather than repairs, input that a parsed dictionary
cannot represent without loss: duplicate mapping keys (a later setter would
replace an earlier one), more than one YAML document, duplicate object names,
and two keys or table columns that map to one spec parameter. A spec must name
objects, keys and columns present in the base. A null column name is refused
even when the table has residual columns. Such tables cannot be resized.
None of the 508 models was refused.

A blank or `~` object section (`6DBuoys:`, `3DBuoys:`, `Lines:`, `LineTypes:`,
`Vessels:`, `WingTypes:`, `ExpansionTables:`, `MorisonElementTypes:`) is read as an empty section,
the same as `[]`. It gives an
empty spec entry and round-trips. A section holding a scalar (`0`, `false`,
text) is refused.

14 models carry a byte-order mark inside the text, where two files appear to
have been joined. libyaml skips the mark; the pure-Python PyYAML parser rejects
it. The finding is recorded in the row for each such model.

## Not in this slice

- Adding or removing objects, and adding keys absent from the base model.
  OrcaFlex applies keys in order, and the insertion position is not established.
- 6D buoy slam data, cylinders, wings, supports and applied loads.
- Vessel types, shapes, links, winches, constraints, clump
  types, flex joints, supports, line contact, VIV data and variable data.
- Resolving `BaseFile` and `IncludeFile` references.
- Binary `.dat` models. `convert_dat_to_yml` is an optional path that needs
  OrcFxAPI and a licence; it is not run by the tests.
- Campaign variables (phase 4) and batch runs (phase 5).

## Regeneration

From the repository root (about ten minutes):

```sh
python -m digitalmodel.solvers.orcaflex.parameterised_model . \
  --select 'docs/domains/orcaflex/**/*.yml' \
  --select 'docs/benchmarks/**/*.yml' \
  --output docs/domains/orcaflex/parameterised_roundtrip
```

`roundtrip.jsonl` has one row per model with the source SHA-256. `summary.json`
fingerprints the table bytes. The command exits non-zero when any model fails a
check. The rows hold paths, key names and counts, not parameter values.
