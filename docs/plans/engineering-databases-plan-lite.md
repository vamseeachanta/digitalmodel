# Engineering databases plan-lite

## Summary

Eight catalogues separate reusable engineering inputs from calculation code.
They cover line pipe, flexible pipe, structural section properties, pipe-soil
stiffness, riser buoyancy modules, coatings and VIV suppression, joints and tensioners.
Six catalogues now contain 116 rows with 65 citation entries. The source
and suitability of each value still require review before engineering use.

## Revision history

| Revision | Date | Change and reason |
| --- | --- | --- |
| 1 | 2026-10-26 | Define catalogue boundaries, units and citation checks before population. |
| 2 | 2026-10-26 | Specify citation URI validation, the numerical precision basis, soil interpretation limits and validation-error handling. |
| 3 | 2026-11-13 | Add the empty riser buoyancy catalogue, signed force convention and explicit engineering-check dispatch (#3953). |
| 4 | 2026-11-16 | Add the empty tensioner catalogue with finite positive capacity and stroke, nullable count and shared citation validation (#3953). |
| 5 | 2026-12-14 | Complete the riser component catalogues with coatings and joints. Require Reynolds ranges for hydrodynamic coefficients and positive bores at both joint ends (#3953). |
| 6 | 2026-12-14 | Define minimum joint wall thickness and require cited conditions for scalar secant stiffness, so neither scalar is treated as a complete joint model (#3953). |
| 7 | 2026-12-31 | Populate six component catalogues. Record retrieval dates, line pipe mass per metre and rig specification sheets. Check mass against geometry and buoyancy against displaced water. |
| 8 | 2027-01-01 | Identify coating products and density bases. Distinguish foam from the assembled module and record the limits of the flexible pipe data. |

Table 1. Plan issue history.

## Existing components and boundaries

- `src/digitalmodel/materials/line_pipe.py` and `materials/database.py` will
  remain the existing geometry and grade interfaces. Their reference tables will
  not be imported into this clean-source catalogue without independent review.
- `src/digitalmodel/subsea/flexible_pipes/` will remain calculation code. A
  separate product-property catalogue will supply future reviewed inputs.
- `data/riser_database/` will retain its current configuration, stackup and
  reference tables. A `structure_properties/` child will extend that database
  with reusable bare-section properties beyond drilling risers. Existing table
  manifests will retain their current scope; the child will have its own schema.
- `src/digitalmodel/geotechnical/database.py` will remain the general soil
  parameter interface. The new soil catalogue will address pipe resistance curves
  and stiffness, including the context absent from isolated seabed model inputs.
  Existing parameters and embedded seabed values will require fresh source review
  before reuse; they will not be promoted automatically.

No calculation consumer will switch inputs in this delivery. Future adapters will
select records explicitly and preserve their citations, conditions and units.

## Shared file and loader contract

Each catalogue directory will contain `schema.json` (JSON Schema 2020-12),
`data.json` and `sources.yml`. The JSON envelope will require `schema_version: 1`,
the database identifier, an exact `units` mapping and a `records` array.
Unknown fields and missing fields will be rejected. Empty arrays will be valid.
Supplied numbers must be finite JSON numbers. Each of the six populated
catalogues requires a calendar date in `retrieved`. Where the schema permits
null, it means the source does not establish the requested quantity.

Every row requires `id`, `status` (`cited` or `synthetic`) and `citation_id`.
IDs will be unique within a catalogue. `sources.yml` will declare
`citation_schema: "schema.json#/$defs/citation"` and hold a `citations` mapping.
Each reference will resolve; unused citations and duplicate JSON or YAML keys
will be rejected. A separate citation entry will identify each distinct value
locator. Several rows from the same table may share a citation.

The citation schema will require all of these keys:

| Field | Meaning and validation |
| --- | --- |
| `title`, `publisher` | Nonblank public bibliographic text. |
| `url`, `catalogue_number` | At least one nonblank locator; a URL will use HTTP or HTTPS and include a valid host and optional numeric port. URI syntax checks will run without optional format packages. User information, scoped IP addresses and future IP-literal syntax will be excluded; ordinary IPv6 literals will be validated explicitly. The unused field may be null. |
| `revision` | Nonblank edition or revision; `not stated` will be explicit when absent in the source. |
| `date` | Valid ISO calendar date of the source, quoted in YAML. The revision identifies any date taken from file or server metadata. |
| `page`, `table` | At least one nonblank exact value locator; the unused field may be null. |
| `source_class` | One of the permitted classes below, or `synthetic_fixture` for tests only. |
| `reuse_terms` | Nonblank record of the terms and permission basis for publishing the extracted values. |

Table 2. Mandatory citation metadata per referenced row.

Permitted engineering source classes will be `mill_catalogue`,
`manufacturer_catalogue`, `public_paper`, `public_thesis`,
`public_agency_report`, `owner_specification_sheet` (an equipment owner's
published specification sheet, such as a drilling rig sheet) and `own_design_basis`.
Standards will never be sources.
A catalogue or paper that merely reproduces a standard table will not establish
an independent clean source for that table. Public access alone will not establish
redistribution permission. An internal design basis will be admitted only after
the maintainer confirms that its generic content and citation can be public;
private identifiers and private source documents will remain outside these files.
Synthetic metadata will identify invented test data and will make no claim of
external publication.

The API will be provided by
`digitalmodel.data_systems.engineering_databases`:

```python
from digitalmodel.data_systems.engineering_databases import (
    load_database,
    load_line_pipe,
    load_flexible_pipe,
    load_structure_properties,
    load_soil_stiffness,
    load_riser_buoyancy,
    load_riser_coatings,
    load_riser_joints,
    load_riser_tensioners,
)

rows = load_line_pipe("data/line_pipe")
rows = load_database("soil_stiffness", "data/soil_stiffness")
```

All nine functions will accept an explicit catalogue directory. The eight named
wrappers will select the matching schema. The directory will supply the reviewed
schema together with its data; schema changes will require review alongside data
changes. Successful reads will return a list of row dictionaries with a resolved
`citation` mapping, preserving input order and numeric units. Errors will raise
`CatalogueValidationError`; no values will be guessed or defaulted. Repository
data will not be bundled into the installed wheel in this delivery; installed
callers will supply a separately retained catalogue directory.

`allow_synthetic=True` will permit invented fixtures only when explicitly passed.
By default, synthetic rows will be rejected. Row status and citation source class
will agree even when this option is enabled. Schema and consistency checks will
not authenticate a source, enforce publication rights or qualify design inputs;
those decisions will remain part of population review.

## Line pipe

Scope will be nominal bare-pipe geometry and specified product strength for a
cited grade and product entry. Coating, tolerances, corrosion allowance, measured
strength, temperature derating and design factors will be outside this schema.

Directory: `data/line_pipe`; API: `load_line_pipe(directory)`.

| Fields | Units | Validation |
| --- | --- | --- |
| `od_m`, `wt_m` | m | Positive; twice wall thickness will be less than OD. |
| `grade` | text | Nonblank source designation; designation alone will not establish qualification. |
| `smys_mpa`, `smts_mpa` | MPa | Positive or null. When both are present, SMTS must be at least SMYS. |
| `mass_kg_per_m` | kg/m | Positive or null. The mass divided by the steel ring area must give 7,750 to 7,950 kg/m³ inclusive. |

Table 3. Line-pipe row fields in addition to shared metadata.

## Flexible pipe

Scope will be equivalent whole-product properties under cited conditions, rather
than layer designs or a reconstruction of proprietary construction details.
Operating envelopes will not be inferred from geometry.

Directory: `data/flexible_pipe`; API: `load_flexible_pipe(directory)`.

| Fields | Units | Validation |
| --- | --- | --- |
| `id_m`, `od_m` | m | Positive; ID will be less than OD. |
| `axial_stiffness_n` | N | Positive equivalent axial rigidity EA. |
| `bending_stiffness_n_m2`, `torsional_stiffness_n_m2` | N*m^2 | Positive equivalent EI and GJ under stated conditions. |
| `dry_mass_kg_per_m` | kg/m | Positive dry product mass per unit length. |
| `minimum_bend_radius_m` | m | Positive; the operating or installation condition will be identified in `test_conditions`. |
| `design_pressure_pa` | Pa | Nonnegative cited internal differential design pressure. |
| `temperature_deg_c` | degC | Finite and above absolute zero; condition for the cited properties. |
| `stiffness_basis` | text | `initial_tangent`, `secant_tension` or `linearised`. |
| `test_conditions` | text | Nonblank description of pressure, temperature, tension, bend regime and applicability, as available from the source. |

Table 4. Flexible-pipe row fields in addition to shared metadata.

Only the diameters are mandatory numeric values. Unreported stiffness
basis and properties are null. Dry mass per metre divided by the wall
annulus area must give 500 to 8,000 kg/m³ inclusive. Stiffness applies
only under the stated conditions.

The damping study gives different outside diameters for the local pipe
and the global riser. The row uses the local geometry and leaves dry mass
null. The catalogue has neither S-N data nor layer stress factors, so the
fleet study records flexible pipe touchdown fatigue as `missing_input`.

## Structure properties

Scope will extend the riser database with generic uniform bare cross-sections:
tubular, rectangular hollow, I-shaped and explicitly described custom sections.
The fields will describe section properties rather than complete assemblies,
buoyancy modules, joints, coatings or fatigue design inputs.

Directory: `data/riser_database/structure_properties`;
API: `load_structure_properties(directory)`.

| Fields | Units | Validation |
| --- | --- | --- |
| `section_type` | text | `circular_tube`, `rectangular_hollow`, `i_section` or `custom`. |
| `section_label` | text | Nonblank public section designation; local y and z axes will be identified by the cited table. |
| `area_m2` | m^2 | Positive material cross-sectional area. |
| `iy_m4`, `iz_m4` | m^4 | Positive centroidal second moments about the cited local axes. |
| `torsion_constant_m4` | m^4 | Positive Saint-Venant torsion constant; a polar moment will not substitute for open sections. |
| `elastic_modulus_pa` | Pa | Positive elastic modulus for the cited material and conditions. |
| `density_kg_per_m3` | kg/m^3 | Positive bare material density. |
| `dry_mass_kg_per_m` | kg/m | Positive and equal to area times density within relative tolerance `1e-6`. |

Table 5. Structural-section row fields in addition to shared metadata.

Clean source classes will be mill or manufacturer catalogues, public papers or
theses, public agency reports and publishable internal design bases. The first
population batch will target a publishable internal generic section design basis
with 12 analytically generated tubular and rectangular sections, independent
formula checks and a public calculation locator. The basis will be issued and
reviewed before any rows are admitted. Estimated effort will be 2 engineering
days. Rounded manufacturer tabulations that cannot satisfy the mass consistency
rule will require an explicit future precision policy, rather than silent changes
to stated values or weakened checks.

## Soil stiffness and pipe-soil interaction

Scope will be positive resistance-magnitude curves per unit pipe length versus
displacement for one direction and one set of soil, geometry and loading
conditions. Cyclic records will be envelopes, not full hysteresis loops. These
records will not be universal soil constants or automatic replacements for model
seabed inputs.

Directory: `data/soil_stiffness`; API: `load_soil_stiffness(directory)`.

| Fields | Units | Validation |
| --- | --- | --- |
| `soil_type` | text | `clay`, `sand`, `silt` or `mixed`. |
| `drainage` | text | `drained`, `undrained` or `partial`. |
| `loading` | text | `monotonic` or `cyclic_envelope`. |
| `direction` | text | `axial`, `lateral` or `vertical`. |
| `pipe_od_m`, `embedment_m` | m | OD positive; embedment nonnegative, measured below the original seabed to the pipe invert. |
| `depth_top_m`, `depth_bottom_m` | m | Nonnegative and ordered, relative to the original seabed; equal bounds will represent a single sampling depth. |
| `displacement_m` | m | At least two nonnegative, strictly increasing displacement magnitudes, starting at zero. |
| `resistance_n_per_m` | N/m | Same length as displacement; nonnegative magnitudes starting at zero. Post-peak softening will be permitted. |
| `initial_secant_stiffness_n_per_m2` | N/m^2 | Positive; resistance at the first nonzero displacement divided by that displacement, within relative tolerance `1e-6`. A zero-resistance first segment will be rejected. |
| `test_conditions` | text | Nonblank test method, stress and strength state, drainage, rate or cycle history, and applicability limits from the source. |

Table 6. Pipe-soil row fields in addition to shared metadata.

Clean source classes will be public papers or theses, public agency reports,
mill or manufacturer test catalogues and publishable internal design bases.
The first population batch will target one open pipe-soil laboratory paper or
thesis with 6 curves, retaining geometry, embedment, soil state and test conditions.
Source selection and exact table or figure locators will precede extraction;
figure digitisation will record the method and uncertainty in `test_conditions`.
Estimated effort will be 4 engineering days including independent digitisation
comparison. Nodal spring stiffness will require multiplication by a documented
tributary length in a future adapter. N/m and N/m^2 will not be interchanged.
Site-specific application, signed unloading, suction and hysteresis will need
additional qualification and potentially a schema revision.

## Riser buoyancy modules

Directory: `data/riser_buoyancy`; API: `load_riser_buoyancy(directory)`.

| Fields | Units | Validation |
| --- | --- | --- |
| `module_od_m`, `length_m` | m | Positive outer diameter and module length. |
| `module_id_m` | m | Nonnegative and strictly less than OD; zero permits a solid can. |
| `foam_density_kg_m3` | kg/m3 | Positive density of the foam material alone. |
| `module_density_kg_m3` | kg/m3 | Positive mean density of the complete assembly, including clamps where specified. |
| `depth_rating_m` | m | Positive cited depth rating. |
| `mass_in_air_kg` | kg | Nonnegative mass in air. |
| `net_buoyancy_n` | N | Finite signed force under the rating condition in the citation locator. |
| `application` | text | `drilling_riser`, `distributed_lazy_wave` or `buoyancy_can`. |

Table 7. Buoyancy-module row fields in addition to shared metadata.

Every key is required. Only the outer diameter is a mandatory numeric
value. Leave foam density null if the source gives only assembly density.
Each reported density must be below 1,100 kg/m³. When mass and length
are available, the same limit applies to mass divided by annular volume
(or outer cylinder volume for an unknown bore). A signed buoyancy rating
requires length, water density and gravity. The loader checks the force
against external displacement and never infers a force from either density.

Permitted source classes are mill or manufacturer catalogues, public papers or
theses, public agency reports and publishable generic design bases
(`own_design_basis`), subject to the shared source and reuse review. Standards
are never sources. Invented `synthetic_fixture` citations require matching
`status: synthetic` rows and explicit `allow_synthetic=True`.

The NTNU study assumes a total module density including clamps in section
7.2.2 and Table 11. Table 22 varies the diameter. The Stavanger optimisation
study lists material density and clamp weight separately in Table 4.2.
Treating that material as foam follows the description in section 4.6.2
and is an assumption. Its assembly density remains unknown.

## Riser tensioners

Directory: `data/riser_tensioners`; API: `load_riser_tensioners(directory)`.

| Fields | Units | Validation |
| --- | --- | --- |
| `kind` | text | `wireline`, `direct_acting` or `telescopic_joint`. |
| `capacity_n` | N | Positive finite cited capacity. |
| `stroke_m` | m | Positive finite cited travel. For wireline units check the citation for wire travel versus cylinder stroke. |
| `count_typical` | 1 (dimensionless) | Null when unknown; otherwise a positive integer. |

Table 8. Tensioner row fields in addition to shared metadata.

All fields are required; unknown fields, nonfinite values, numeric strings and
booleans are rejected. Units are exact; no conversion or default count is supplied.
Capacity and stroke bounds are catalogue admission choices, not product criteria;
a cited zero-stroke category would require a schema review. No cross-field
geometry relationship or operating condition is inferred.
The shared source classes include published rig specification sheets
(`owner_specification_sheet`). Standards are never sources. Synthetic
fixtures require matching status and explicit opt-in. Product performance and
engineering suitability require separate review of the cited conditions.

## Riser coatings, insulation and vortex-induced vibration (VIV) suppression

`load_riser_coatings(directory)` reads `data/riser_coatings`. Every field is
required. Use null for unavailable thickness, density, conductivity or coefficients.

| Fields | Units | Validation |
| --- | --- | --- |
| `kind` | text | `fbe`, `three_layer_pp`, `insulation`, `strake` or `fairing`. |
| `product` | text | Nonblank product or series name from the citation. |
| `thickness_m` | m | Positive thickness or null. |
| `density_kg_m3` | kg/m3 | Positive density or null. |
| `density_basis` | text | `material`, `powder` or `cured_film`. Null exactly when density is null. |
| `thermal_conductivity_w_m_k` | W/(m*K) | Positive or null. |
| `drag_coefficient`, `added_mass_coefficient` | 1 (dimensionless) | Each is nonnegative or null. Either value requires a Reynolds range. |

Table 9. Coating and VIV suppression fields in addition to shared metadata.

Use the density basis when comparing products. Powder density does not
establish the mass of a cured film. The Nap-Gard 7-2500 sheet gives
conductivity with a cubic length in the denominator. Conversion to W/(m*K)
is not established, so the catalogue leaves the field null.

For either non-null coefficient, include `Re=<lower>-<upper>` alongside the
exact locator in `page` or `table`. Both bounds must be finite, positive and
strictly increasing. Decimal and scientific notation are supported.
Permitted sources are mill or manufacturer catalogues, public papers or theses,
public agency reports and publishable generic design bases under the shared contract.

## Riser flex, stress and keel joints

`load_riser_joints(directory)` reads `data/riser_joints`. Every field is required.
Use null for unavailable geometry, grade, stiffness or ratings.

| Fields | Units | Validation |
| --- | --- | --- |
| `kind` | text | `flex_joint`, `tapered_stress_joint` or `keel_joint`. |
| `rotational_stiffness_nm_per_deg` | N*m/deg | Positive secant stiffness or null. A value requires cited angle, temperature and tension conditions. |
| `angle_rating_deg` | deg | Positive or null. |
| `length_m`, `od_top_m`, `od_base_m` | m | Positive length and outside diameters. |
| `wall_m` | m | Positive minimum wall along the joint. Twice this minimum must be less than each outside diameter. |
| `material_grade` | text | Nonblank grade designation. |
| `tension_rating_n` | N | Positive or null. |

Table 10. Joint fields in addition to shared metadata.

`wall_m` does not describe a tapered stress joint's wall profile. Local walls and
taper geometry need a separate cited source before engineering use. The minimum
wall check alone does not establish either end bore. The wall check applies
only where both a minimum wall and an end diameter are available.

A non-null rotational stiffness is a secant stiffness at stated conditions,
not a stiffness curve. One citation `page` or `table` locator must contain
`angle_deg=<value>; temperature_deg_c=<value>; tension_n=<value>` alongside the
source location. All three values must be finite, the angle must be positive
and tension nonnegative; signed temperature and scientific notation are allowed.
Each condition must occur once in that locator, with whitespace, a comma or a
semicolon after its value. A curve and its applicable conditions are still
needed to establish behaviour away from the cited point.

Permitted sources are mill or manufacturer catalogues, public papers or theses,
public agency reports and publishable generic design bases under the shared contract.
Check the service conditions before applying a joint or coating rating.

## Numerical validation basis

The two consistency checks will apply one shared catalogue precision policy,
rather than a material, manufacturing or design tolerance. The relative limit
will be one part per million, with no absolute allowance. The comparison will
follow [PEP 485 (2015), Proposed Implementation](https://peps.python.org/pep-0485/#proposed-implementation):
the absolute difference will not exceed `1e-6` times the larger magnitude.
Strictly positive schema fields will make an absolute allowance unnecessary;
small values will retain the same relative check.

Derived values will be computed from the operands as stored in the row, including
analytically generated section areas; only the derived result will then be rounded
to at least seven significant decimal digits. Operand source precision will be
retained, but operand rounding before storage will not be charged to this internal
consistency budget. For `x = c * 10^e`, with `1 <= c < 10`, the last retained place
will be `10^(e-6)` and half a place will be `0.5 * 10^(e-6)`. Dividing by
`x >= 10^e` will bound that rounding contribution by `5e-7`. The `1e-6` policy
will provide an equal remaining margin. This will be a declared catalogue
precision budget, not a value prescribed by PEP 485 or a claim about source
accuracy. Independently rounded operands, measured uncertainty or coarser tables
will require a separately reviewed precision basis before population; passing
this numerical check alone will not establish engineering suitability.

For the synthetic section, `0.01 m^2 * 1000 kg/m^3` will give `10 kg/m`.
The acceptance tests will bracket the limit using deviations of `0.000009`
and `0.000011 kg/m`, on both sides, and will repeat the scale check near
`1e-11 kg/m`. For the synthetic soil segment, `10 N/m / 0.01 m` will give
`1000 N/m^2`; deviations of `0.0009` and `0.0011 N/m^2` will bracket the limit.
These will be invented numerical controls, not qualified engineering data.
The regression brackets will detect a tolerance drift beyond 0.9 to 1.1 times
the declared limit; they will not resolve changes inside that interval.

The temperature bound will follow the freely available BIPM
[The International System of Units (SI), 9th edition, v4.01 (2026)](https://doi.org/10.59161/AUEZ1291),
section 2.3.1, "The kelvin", page 129. The Celsius relation will give
`t/degC = T/K - 273.15`. This catalogue will require strictly positive
thermodynamic temperature; therefore `temperature_deg_c > -273.15` will apply.
Tests will cover below, at and above this bound. This unit definition will
support a validation limit only; standards-derived product values will remain
excluded from the catalogue, and service-temperature qualification will remain
outside this check.

## Verification and acceptance

Tests check each schema, the cited rows and the two empty catalogues.
Synthetic fixtures will exercise required citation fields, exact units, citation
joins, source classes, dates, duplicate keys and IDs, numeric type and finiteness,
synthetic opt-in, and the engineering relationships listed above. Positive tests
will cover every permitted source class using invented metadata, without claiming
that those fixtures are engineering evidence.

File-level checks will cover the repository structure, engineering writing
register, JSON and YAML parsing, whitespace, conflict markers, source compilation,
licence headers, file size, LFS attributes and publication text restrictions.
The register and inventory must match the populated catalogue counts.

## Reproduce

Run from the repository root.

```bash
PYTHONPATH=src uv run python -m pytest tests/data_systems/test_engineering_databases.py tests/data_systems/test_riser_buoyancy_catalogue.py tests/data_systems/test_riser_tensioner_catalogue.py -q
PYTHONPATH=src uv run python -m pytest tests/riser_capability/test_riser_inventory.py tests/riser_capability/test_database_register.py tests/riser_capability/test_fleet_brute_force.py -q
PYTHONPATH=src uv run python scripts/riser_capability/build_riser_inventory.py --check
PYTHONPATH=src uv run python scripts/riser_capability/build_database_register.py --check
```

## Run-it-yourself prompt

Run the commands above. Check that every production row resolves to a
citation in its catalogue. Verify that synthetic rows require explicit
opt-in and that invalid geometry and missing Reynolds ranges fail validation.

## Continual improvement

Recheck product conditions and publication dates when new editions appear.
Keep measured properties separate from assumptions in reference designs.
