# Subsea connectors knowledge pack

| Header | Value |
| --- | --- |
| Module | subsea/connectors |
| Repository | digitalmodel |
| Package path | src/digitalmodel/subsea/connectors |
| Pack revision | 0 |
| Code revision (BASE) | dce383204899a5dd369f83db6bfbf1c95d708799 |
| Implementation-map revision (MAP) | 3256bab95f84da3d9fadce8d5dcf8458d66d1eb4 |
| Map data revision | 270c8759c374b67a7f032953e7fcdb14e0224461 |
| Analysis family | Engineering calculations (EC) |
| Quality role | Engineering calculations quality manager |
| Status | DRAFT |

Source citations resolve at BASE, except citations to `docs/registry/implementation-map.yaml`, which resolve at MAP; its data revision is the recorded historical search basis. `[docs/registry/implementation-map.yaml:L1-L3]`

Accuracy update, 2026-12-18: statements marked `main 205ab782a` were checked against that revision; all other citations keep the code pin above.

Current calculation update for FIX 109. The findings below describe the pinned revision.
The connector screen now checks both bending signs at the bore and outside surface with
Lamé pressure stresses. The R1 example with a supplied 233 mm seal gives body utilisation
0.78634. A pressurised mechanical or clamped connection needs a supplied seal diameter
for acceptance. The bending check includes MBR/R when the caller supplies
`minimum_bend_radius`. Otherwise the verdict covers stress only.
A welded connection uses its welded bore in the end-cap thrust and refuses a supplied
seal diameter. `verify_connector` refuses nonfinite pressure, axial load and moment,
negative preload or seating force, and Boolean, NaN, None, complex or time values.
See [the worked checks](../../../../../tests/subsea/connectors/test_connector_design.py).

## 1. Purpose and scope

The package computes annular section properties, pressure thrust, connector body and seal utilisation, restrained thermal loads, elastic curvature stress, signed-radius fatigue assessment and a structural line-type export. `[src/digitalmodel/subsea/connectors/__init__.py:L4-L29]` On main it also exports `build_jumper_line`, which assembles one fixed-end line between supplied hub positions and end orientations. `[src/digitalmodel/subsea/connectors/__init__.py:L11-L18]` (main 205ab782a)

The domain registry records `subsea` as stable; this is a domain metadata value, not evidence of connector design qualification. `[docs/registry/module-routing.yaml:L617-L622]`

Fatigue uses a homogeneous elastic section at one fixed hot spot and delegates cycle counting and damage; flexible-pipe layer qualification is excluded. `[src/digitalmodel/subsea/connectors/fatigue.py:L4-L8]` `[src/digitalmodel/subsea/connectors/fatigue.py:L95-L106]`

The export is a General line-type fragment plus, on main, one fixed-end line assembled by `build_jumper_line` `[src/digitalmodel/subsea/connectors/orcaflex_export.py:L126-L235]` (main 205ab782a); contents, hydrodynamic and damping inputs for a qualified dynamic simulation, a worked tree-to-manifold example and clause-level API 17R/17J/17B citations are deferred under #2007 (open) `[src/digitalmodel/subsea/connectors/__init__.py:L16-L18]` (main 205ab782a); it establishes no solver load or dynamic response result. `[src/digitalmodel/subsea/connectors/orcaflex_export.py:L67-L80]` `[src/digitalmodel/subsea/connectors/__init__.py:L13-L14]`

## 2. Inputs and outputs

The inventory below tracks the current package. Historical evidence retains its original revision.

| Public symbol | Inputs and result | Source |
| --- | --- | --- |
| `BendingResult` | Curvature, stress, moment and utilisation | [src/digitalmodel/subsea/connectors/bending_analysis.py:L29-L36] |
| `bending_from_radius` | Section and radius to elastic bending result | [src/digitalmodel/subsea/connectors/bending_analysis.py:L39-L79] |
| `ConnectorType` | Connection category | [src/digitalmodel/subsea/connectors/connector_design.py:L76-L81] |
| `ConnectorMaterial` | Strength and modulus in Pa | [src/digitalmodel/subsea/connectors/connector_design.py:L85-L90] |
| `ConnectorCheckResult` | Force, stress and seal checks | [src/digitalmodel/subsea/connectors/connector_design.py:L94-L111] |
| `ConnectorCheckResult.utilisation` | Greater of body and seal utilisation | [src/digitalmodel/subsea/connectors/connector_design.py:L109-L111] |
| `end_cap_force` | Pressure and diameter to thrust in N | [src/digitalmodel/subsea/connectors/connector_design.py:L114-L131] |
| `verify_connector` | Loads, section and material to governing check | [src/digitalmodel/subsea/connectors/connector_design.py:L134-L233] |
| `JumperFatigueResult` | Stress history and fatigue result | [src/digitalmodel/subsea/connectors/fatigue.py:L26-L30] |
| `assess_jumper_fatigue` | Signed radii and exposure to fatigue assessment | [src/digitalmodel/subsea/connectors/fatigue.py:L62-L106] |
| `JumperType` | Jumper category | [src/digitalmodel/subsea/connectors/jumper_catalog.py:L20-L23] |
| `JumperSpec` | Required checks and dynamic flag | [src/digitalmodel/subsea/connectors/jumper_catalog.py:L27-L33] |
| `get_jumper_spec` | Category to catalogue entry | [src/digitalmodel/subsea/connectors/jumper_catalog.py:L58-L60] |
| `build_jumper_line_type` | Structural properties to line type | [src/digitalmodel/subsea/connectors/orcaflex_export.py:L44-L111] |
| `build_jumper_line` | Hub and section data to fixed-end line | [src/digitalmodel/subsea/connectors/orcaflex_export.py:L126-L235] |
| `PipeSection` | Outer diameter and wall in m | [src/digitalmodel/subsea/connectors/section_properties.py:L22-L69] |
| `PipeSection.inner_diameter` | Bore diameter in m | [src/digitalmodel/subsea/connectors/section_properties.py:L43-L45] |
| `PipeSection.area` | Steel area in m² | [src/digitalmodel/subsea/connectors/section_properties.py:L48-L52] |
| `PipeSection.bore_area` | Internal area in m² | [src/digitalmodel/subsea/connectors/section_properties.py:L55-L57] |
| `PipeSection.moment_of_inertia` | Second moment in m⁴ | [src/digitalmodel/subsea/connectors/section_properties.py:L60-L64] |
| `PipeSection.section_modulus` | Elastic modulus of section in m³ | [src/digitalmodel/subsea/connectors/section_properties.py:L67-L69] |
| `ThermalResult` | Strain, growth, stress and force | [src/digitalmodel/subsea/connectors/thermal_expansion.py:L39-L45] |
| `thermal_expansion_load` | Temperature change and restraint to growth and force | [src/digitalmodel/subsea/connectors/thermal_expansion.py:L48-L94] |

Table 1. Public definitions and their implementation.

### Inputs

| Input / entry point | Unit | Domain actually enforced | Default / source |
| --- | --- | --- | --- |
| `PipeSection(outer_diameter, wall_thickness)` | m | Outer diameter > 0; 0 < wall < diameter/2; finiteness is not generally enforced | Both required. `[src/digitalmodel/subsea/connectors/section_properties.py:L23-L40]` |
| `ConnectorMaterial(name, smys, youngs_modulus)` | Pa for strengths/modulus | Dataclass has no numerical validation | Name and SMYS required; modulus default is a code assumption. `[src/digitalmodel/subsea/connectors/connector_design.py:L81-L87]` |
| `end_cap_force(internal_pressure, seal_mean_diameter)` | Pa, m | No explicit validation | Both required. `[src/digitalmodel/subsea/connectors/connector_design.py:L111-L126]` |
| `verify_connector`: pressure, axial load, moment, preload, seating force | Pa, N, N.m, N, N | No explicit finite/sign checks; tension positive | Applied axial, moment, preload and seating force default to zero; seal diameter defaults to bore; usage factor and connector type have code defaults. `[src/digitalmodel/subsea/connectors/connector_design.py:L129-L165]` |
| `thermal_expansion_load`: length, temperature increment, expansion coefficient, modulus, restraint | m, K or degC increment, 1/K, Pa, 1 | Restraint constrained to [0,1]; other inputs have no explicit validation | Length and increment required; coefficient, modulus and full restraint have code defaults. `[src/digitalmodel/subsea/connectors/thermal_expansion.py:L47-L78]` |
| `bending_from_radius`: section, radius, modulus, allowable | m, Pa, Pa | Radius > 0; other scalar domains not checked | Modulus has a code default; allowable defaults to positive infinity. `[src/digitalmodel/subsea/connectors/bending_analysis.py:L36-L66]` |
| `get_jumper_spec` / `JumperSpec` | 1 | Enum lookup; catalogue carries rigid, flexible and vertical entries | Custom entries default to an empty check tuple and `dynamic=False`. `[src/digitalmodel/subsea/connectors/jumper_catalog.py:L20-L60]` |
| `assess_jumper_fatigue`: radius history, modulus, block/design duration, fatigue factor, SCF, curve, environment | m, Pa, years, years, 1, 1, labels | At least 2 finite nonzero radii; finite positive modulus; finite SCF >= 1; finite section; dynamic or fatigue entry | Modulus and durations required; factor/SCF default to unity; curve/environment defaults select a library branch rather than qualify a component. `[src/digitalmodel/subsea/connectors/fatigue.py:L33-L59]` `[src/digitalmodel/subsea/connectors/fatigue.py:L62-L106]` |
| `build_jumper_line_type`: name, dry mass, EA, local (EI_x, EI_y), GJ | label, kg/m, N, N.m2, N.m2 | Dynamic entry; nonempty name; finite section; finite positive mass/EA; two finite nonnegative EI values; finite nonnegative GJ; booleans rejected for properties | All structural properties required; fluid contents mass excluded. `[src/digitalmodel/subsea/connectors/orcaflex_export.py:L29-L99]` |

### Outputs and conventions

| Output | Units / convention | Evidence |
| --- | --- | --- |
| `PipeSection` properties | Bore m; steel/bore area m2; inertia m4; section modulus m3 | `[src/digitalmodel/subsea/connectors/section_properties.py:L42-L69]` |
| `ConnectorCheckResult` | Forces N; equivalent/allowable stress Pa; utilisation dimensionless; governing label; boolean; notes | `[src/digitalmodel/subsea/connectors/connector_design.py:L90-L108]` `[src/digitalmodel/subsea/connectors/connector_design.py:L217-L228]` |
| `ThermalResult` | Strain 1; free growth m; fully restrained stress Pa; reacted axial force N | `[src/digitalmodel/subsea/connectors/thermal_expansion.py:L37-L44]` `[src/digitalmodel/subsea/connectors/thermal_expansion.py:L80-L88]` |
| `BendingResult` | Curvature 1/m; stress Pa; moment N.m; utilisation 1; pass boolean | `[src/digitalmodel/subsea/connectors/bending_analysis.py:L25-L33]` |
| `JumperFatigueResult` | Signed stress history MPa and shared assessment result; radius sign retains bending direction at one fixed hot spot | `[src/digitalmodel/subsea/connectors/fatigue.py:L25-L30]` `[src/digitalmodel/subsea/connectors/fatigue.py:L56-L59]` `[docs/skills/fatigue-assessment/SKILL.md:L51-L60]` |
| Export dictionary | Geometry m; mass tonnes/m; stiffness kN and kN.m2; local x/y EI order; no global coordinates or phase supplied | `[src/digitalmodel/subsea/connectors/orcaflex_export.py:L55-L76]` `[src/digitalmodel/subsea/connectors/orcaflex_export.py:L101-L110]` |

Applied compression is retained in body stress, while seal separation clamps applied axial load at zero; moment is signed and only one axial-plus-bending fibre is evaluated. `[src/digitalmodel/subsea/connectors/connector_design.py:L174-L187]`

No global coordinate origin or phase convention is defined by these scalar calculations; the exported fragment leaves geometry and connections to model assembly. `[src/digitalmodel/subsea/connectors/thermal_expansion.py:L80-L88]` `[src/digitalmodel/subsea/connectors/bending_analysis.py:L61-L72]` `[src/digitalmodel/subsea/connectors/orcaflex_export.py:L73-L76]`

## 3. Method and governing standards

| Method / implementation | Executed calculation / reference boundary |
| --- | --- |
| `PipeSection` properties | Bore subtraction, annular area, circular inertia and elastic section modulus; source names Roark's Formulas for Stress and Strain, eighth edition, Table 9.1. `[src/digitalmodel/subsea/connectors/section_properties.py:L8-L12]` `[src/digitalmodel/subsea/connectors/section_properties.py:L42-L69]` |
| `end_cap_force` and `verify_connector` | Pressure times seal area; body uses axial force/area, moment/section modulus and thin-wall hoop stress in a plane-stress von Mises expression; seal uses preload minus separation. API 17D, API 17R and ISO 13628-1 are named without edition or clause identifiers. `[src/digitalmodel/subsea/connectors/connector_design.py:L20-L60]` `[src/digitalmodel/subsea/connectors/connector_design.py:L174-L215]` |
| `thermal_expansion_load` | Strain = coefficient times temperature increment; free growth = strain times length; full stress = modulus times strain; force = full stress times area times restraint. API 17R / ISO 13628-1 and Roark chapter 1 are named without a standard edition or clause. `[src/digitalmodel/subsea/connectors/thermal_expansion.py:L13-L27]` `[src/digitalmodel/subsea/connectors/thermal_expansion.py:L80-L88]` |
| `bending_from_radius` | Curvature = reciprocal radius; elastic stress = modulus times outer radius divided by bend radius; moment = modulus times inertia divided by radius. API 17R, DNV-ST-F101 and API 17J/17B are named, with no edition or clause; no manufacturer MBR is an input to the function. `[src/digitalmodel/subsea/connectors/bending_analysis.py:L1-L16]` `[src/digitalmodel/subsea/connectors/bending_analysis.py:L36-L73]` |
| `_stress_history`, `assess_jumper_fatigue` | Signed elastic bending stress is multiplied by supplied SCF, converted Pa to MPa, then sent to `AssessmentInput` and `assess_fatigue`; no local S-N or Miner implementation. `[src/digitalmodel/subsea/connectors/fatigue.py:L33-L59]` `[src/digitalmodel/subsea/connectors/fatigue.py:L95-L106]` |
| `build_jumper_line` | (added after the pin) Takes a `build_jumper_line_type` fragment, a line name, End A/End B hub positions (m) and orientations (deg), section lengths and target segment lengths; returns `GenericLine` data with both ends `Fixed`, infinite x/y/twisting end stiffness, and no contents, hydrodynamics, damping or design acceptance; raises `ValueError` for a blank name or reference, a name equal to the line type's name, non-finite vectors, non-positive or mismatched length tables, or a total length shorter than the hub-to-hub distance. `[src/digitalmodel/subsea/connectors/orcaflex_export.py:L114-L235]` (main 205ab782a) |
| `build_jumper_line_type` | Supplied structural properties are divided by SI unit factors; source names BIPM, SI Brochure, ninth edition (2019), Tables 7 and 8; no material stiffness or code acceptance is derived. `[src/digitalmodel/subsea/connectors/orcaflex_export.py:L22-L26]` `[src/digitalmodel/subsea/connectors/orcaflex_export.py:L67-L76]` `[src/digitalmodel/subsea/connectors/orcaflex_export.py:L101-L110]` |

UNVERIFIED: U1 — API 17R, ISO 13628-1, API 17J, DNV-ST-F101 and API 17D editions, titles, clause-level applicability and design acceptance are not established by these broad source references; clause text not checked against the licensed copy. The same limitation applies to API 17B and the cited Roark material; issue pending (1). `[src/digitalmodel/subsea/connectors/connector_design.py:L20-L60]` `[src/digitalmodel/subsea/connectors/bending_analysis.py:L13-L16]` `[src/digitalmodel/subsea/connectors/thermal_expansion.py:L24-L27]` `[src/digitalmodel/subsea/connectors/section_properties.py:L8-L12]`

UNVERIFIED: U2 — The fatigue guide names DNV-RP-C203, Fatigue design of offshore steel structures, 2021, S-N curves in air / S-N curves in seawater with cathodic protection, but explicitly states that the library was checked against 2011; 2021 agreement remains unestablished. ASTM E1049-85, Standard Practices for Cycle Counting in Fatigue Analysis, Rainflow Counting is also named; clause text not checked against the licensed copy. #2007. `[docs/skills/fatigue-assessment/SKILL.md:L68-L73]`

UNVERIFIED: U3 — Standards-derived provenance sidecars and qualification of the default acceptance factors are not established by the local result constructors, which emit numeric results and notes without a `Citation` field; issue pending (1), #3342. `[src/digitalmodel/subsea/connectors/connector_design.py:L90-L103]` `[src/digitalmodel/subsea/connectors/connector_design.py:L217-L228]` `[src/digitalmodel/subsea/connectors/bending_analysis.py:L25-L33]` `[src/digitalmodel/subsea/connectors/thermal_expansion.py:L37-L44]`

## 4. Validated worked examples

Execution record: all rows below passed in the BASE run of `PYTHONPATH=src uv run --no-sources python -m pytest tests/subsea/connectors -q -rA -p no:cacheprovider --basetemp=<scratch>`; the after-edit run also passed all 78 tests with identical outcomes. The test sources define the synthetic inputs and assertions; the results are execution observations at the header pin, not design qualification. `[tests/subsea/connectors/test_fatigue_integration.py:L4-L11]` `[tests/subsea/connectors/test_orcaflex_export.py:L4-L7]`

### Independent synthetic and closed-form checks (6 cases)

The fatigue fixture substitutes only a deliberately synthetic cubic curve, with independently written stress, cycle, damage and exposure expectations; it does not validate a standards curve. `[tests/subsea/connectors/test_fatigue_integration.py:L33-L51]`

| Case | Input and independent expected result | Tolerance and basis | Existing test node / offline result |
| --- | --- | --- | --- |
| V1 signed elastic cycle | Inline synthetic radii [10,-10,10] m, E = 1e9 Pa, diameter 0.2 m, wall 0.020 m, SCF 2: stresses [20,-20,20] MPa; damage 1/125; life 125 years; utilisation 0.4 | `pytest.approx` default: relative 1e-6 or absolute 1e-12, arithmetic comparison | `tests/subsea/connectors/test_fatigue_integration.py::test_jumper_damage_independent_synthetic_curve` — PASS. `[tests/subsea/connectors/test_fatigue_integration.py:L54-L89]` |
| V2 quarter-year exposure | Inline unequal signed curvatures; one block, duration 0.25 years; life 125/36 years; utilisation 72/25; criterion exceeded | Same arithmetic tolerance as V1 | `tests/subsea/connectors/test_fatigue_integration.py::test_jumper_signed_curvature_and_exposure_independent[quarter-year]` — PASS. `[tests/subsea/connectors/test_fatigue_integration.py:L92-L152]` |
| V3 one-year exposure | Same synthetic block, duration 1 year; life 125/9 years; utilisation 18/25; criterion met | Same arithmetic tolerance as V1 | `tests/subsea/connectors/test_fatigue_integration.py::test_jumper_signed_curvature_and_exposure_independent[one-year]` — PASS. `[tests/subsea/connectors/test_fatigue_integration.py:L92-L152]` |
| V4 repeated blocks | Three synthetic blocks, duration 0.75 years; life 125/36 years; utilisation 72/25; criterion exceeded | Same arithmetic tolerance as V1 | `tests/subsea/connectors/test_fatigue_integration.py::test_jumper_signed_curvature_and_exposure_independent[three-blocks]` — PASS. `[tests/subsea/connectors/test_fatigue_integration.py:L92-L152]` |
| V5 repeated blocks at fixed duration | Three synthetic blocks, duration 0.25 years; life 125/108 years; utilisation 216/25; criterion exceeded | Same arithmetic tolerance as V1 | `tests/subsea/connectors/test_fatigue_integration.py::test_jumper_signed_curvature_and_exposure_independent[three-blocks-fixed-time]` — PASS. `[tests/subsea/connectors/test_fatigue_integration.py:L92-L152]` |
| V6 structural unit conversion | Inline synthetic inputs: diameter 0.25 m, wall 0.025 m; 250 kg/m, EA 4000000 N, EI (20000,30000) N.m2, GJ 10000 N.m2; expected bore 0.20 m, mass 0.25 tonnes/m, EA 4000 kN, EI (20,30) kN.m2, GJ 10 kN.m2 | Exact dictionary values except bore, which uses `pytest.approx`; independent SI divisions written in test | `tests/subsea/connectors/test_orcaflex_export.py::test_structural_line_type_has_hand_calculated_units` — PASS. `[tests/subsea/connectors/test_orcaflex_export.py:L27-L67]` |

### Regression examples (3 cases)

| Case | Expected behaviour / qualification boundary | Existing test node / offline result |
| --- | --- | --- |
| R1 combined connector check | Inline synthetic load case compares body utilisation with 0.653 +/- 0.005 and pressure thrust with 1.471e6 N at relative 1e-3; the asserted body target is not independently derived in this test | `tests/subsea/connectors/test_connector_design.py::test_within_capacity_passes` — PASS. `[tests/subsea/connectors/test_connector_design.py:L63-L82]` |
| R2 library-curve integration | Stress range and damage are compared to the same library curve queried at runtime; this is not independent curve validation | `tests/subsea/connectors/test_fatigue_integration.py::test_signed_radius_cycles_have_hand_checkable_damage` — PASS. `[tests/subsea/connectors/test_fatigue_integration.py:L155-L167]` |
| R3 supplied SCF integration | Full assessment is compared with the shared assessment called directly on the scaled history; this establishes wiring consistency | `tests/subsea/connectors/test_fatigue_integration.py::test_supplied_scf_is_applied_before_counting` — PASS. `[tests/subsea/connectors/test_fatigue_integration.py:L170-L180]` |

The zero-damage test expects zero damage and a null life, not a numerical zero life. `[tests/subsea/connectors/test_fatigue_integration.py:L183-L189]`

## 5. QA gates

Gate selection follows AQG r0, section 10, Python calculations; G5 follows section 9. These are pack check definitions, not completed engineering gate signatures. (AQG r0, sections 9–11.)

| Gate | Applicability / route | Check IDs |
| --- | --- | --- |
| G0 | Applicable: geometry, explicit units and input-domain checks for the package functions; standards gaps stay explicit | C01–C04 |
| G1 | Applicable: native imports and offline pytest; exported structural data are passed through `ProjectInputSpec`, `GenericModelBuilder` and YAML round-trip, with solver binding rejected by the existing guarded test; target-program loading remains outside this calculation check | C05–C06. `[tests/subsea/connectors/test_orcaflex_export.py:L70-L129]` |
| G2 | Applicable: independent synthetic damage/exposure arithmetic, SI conversion and elastic thermal scaling; no physical flexible-pipe or complete model qualification | C07–C09. `[tests/subsea/connectors/test_fatigue_integration.py:L54-L152]` `[tests/subsea/connectors/test_orcaflex_export.py:L49-L67]` `[tests/subsea/connectors/test_connector_design.py:L150-L162]` |
| G3 | NOT_APPLICABLE: these functions do not integrate structural dynamics in time; ordered samples are consumed by fatigue assessment | `[src/digitalmodel/subsea/connectors/fatigue.py:L95-L106]` `[src/digitalmodel/subsea/connectors/orcaflex_export.py:L73-L76]` |
| G4 | NOT_APPLICABLE: no diffraction mesh or hydrostatics calculation is produced by the structural export | `[src/digitalmodel/subsea/connectors/orcaflex_export.py:L67-L76]` |
| G5 | Applicable: retain traceable example outcomes, input basis, source pins and gaps for any later analysis appendix | C10–C11. (AQG r0, section 9.) |

| Check | Function/output and executable evidence | Numeric pass criterion and unit | Gate |
| --- | --- | --- | --- |
| C01 | `PipeSection`: `tests/subsea/connectors/test_connector_design.py::test_invalid_section` | 1 invalid wall rejected; 0 accepted invalid cases (count) | G0. `[tests/subsea/connectors/test_connector_design.py:L49-L51]` |
| C02 | `thermal_expansion_load` restraint and `bending_from_radius` radius: `tests/subsea/connectors/test_connector_design.py::test_thermal_invalid_restraint` and `tests/subsea/connectors/test_connector_design.py::test_bending_invalid_radius` | 2 ValueErrors for the supplied invalid inputs; 0 accepted invalid cases (count) | G0. `[tests/subsea/connectors/test_connector_design.py:L165-L168]` `[tests/subsea/connectors/test_connector_design.py:L185-L187]` |
| C03 | `_stress_history`: parametrized invalid history and material/SCF tests in the fatigue test file | 9 invalid history/material/SCF cases rejected; 0 accepted invalid cases (count) | G0. `[tests/subsea/connectors/test_fatigue_integration.py:L198-L214]` |
| C04 | `build_jumper_line_type`: static entry, empty name, invalid mass/EA/EI/GJ, missing axis/property and nonfinite-section tests | 42 invalid inputs rejected; 0 accepted invalid cases (count) | G0. `[tests/subsea/connectors/test_orcaflex_export.py:L141-L206]` |
| C05 | Execute all three connector test files with the section-4 command | 78 passed, 0 failed, 0 skipped, 0 NOT_RUN (tests); code pin recorded | G1. `[tests/subsea/connectors/test_connector_design.py:L41-L195]` `[tests/subsea/connectors/test_fatigue_integration.py:L54-L214]` `[tests/subsea/connectors/test_orcaflex_export.py:L49-L206]` |
| C06 | `tests/subsea/connectors/test_orcaflex_export.py::test_export_and_yaml_builder_neither_import_nor_probe_solver_binding` | 1 guarded subprocess completes with exit 0 (status); 0 forbidden imports/probes (count) | G1. `[tests/subsea/connectors/test_orcaflex_export.py:L97-L129]` |
| C07 | V1–V5: signed stress MPa, counted cycles, damage 1, life years and utilisation 1 | 5 cases match independent hand expectations within max(1e-6 times absolute expected, 1e-12) in the quantity's units | G2. `[tests/subsea/connectors/test_fatigue_integration.py:L54-L152]` |
| C08 | V6: line-type mass tonnes/m, EA kN, EI/GJ kN.m2 and bore m | 1 dictionary matches exact converted stiffness/mass values; bore error within max(1e-6 times 0.20, 1e-12) m | G2. `[tests/subsea/connectors/test_orcaflex_export.py:L49-L67]` |
| C09 | `tests/subsea/connectors/test_connector_design.py::test_thermal_expansion_load`: strain, growth, full stress and half-restraint force | Relative error <= 1e-6 or absolute error <= 1e-12 in strain 1, growth m, stress Pa and force N; reacted force ratio 0.5 | G2. `[tests/subsea/connectors/test_connector_design.py:L150-L162]` |
| C10 | Resolve all source locators in this pack at BASE or the explicitly named MAP; read 10 samples against the claim | 0 nonexistent/out-of-range citations; 10/10 sampled claims supported (count) | G5; documentation check, not a standards signature |
| C11 | Read the section-4 nodes from both offline logs and compare their outcomes and pins | 9/9 example records present; 0 changed outcomes; 2 run records name the same code pin (count) | G5; evidence completeness, not design acceptance |

## 6. Known failure modes and pitfalls

sweep: 33 found

The sweep counts the 33 semantic sites S01–S33 below, including explicit sentinels and guarded conversions; a site is not automatically a defect. The package has no swallowed `except`, skipped-record `continue`, error-path empty return, epoch fallback or cache write; the only explicit `float(value)` conversion is guarded against non-real and nonfinite values. `[src/digitalmodel/subsea/connectors/orcaflex_export.py:L29-L40]` `[src/digitalmodel/subsea/connectors/connector_design.py:L129-L228]` `[src/digitalmodel/subsea/connectors/thermal_expansion.py:L47-L89]` `[src/digitalmodel/subsea/connectors/bending_analysis.py:L36-L73]` `[src/digitalmodel/subsea/connectors/fatigue.py:L33-L106]` `[src/digitalmodel/subsea/connectors/jumper_catalog.py:L26-L60]` `[src/digitalmodel/subsea/connectors/section_properties.py:L36-L69]`

Exact discovery commands (run on the package's Python files; documentation is excluded):

```text
rg -n -i 'except|continue|return None|return \[\]|return \{\}|= 0(\.0)?\b|1970|0\.05|5 ?%|\b(int|float)\(|unit|cache' src/digitalmodel/subsea/connectors --glob '*.py'
rg -n 'default|float\("|= [0-9]|max\(|isfinite|raise|return|/ 1e6|_N_PER_KN|_KG_PER_TONNE' src/digitalmodel/subsea/connectors --glob '*.py'
```

Each row records source-observed behaviour rather than a historical incident date; issue references identify the relevant qualification or integration follow-up. `[src/digitalmodel/subsea/connectors/__init__.py:L13-L14]`

| Site | Symptom / cause | Existing detection check or explicit gap | Follow-up / pinned evidence |
| --- | --- | --- | --- |
| S01 | Material modulus is defaulted without input validation | no detection check exists | #3342. `[src/digitalmodel/subsea/connectors/connector_design.py:L81-L87]` |
| S02 | Omitted applied axial load becomes 0 N | R1 supplies an explicit load; no detection check exists for an omitted design load | #3342. `[src/digitalmodel/subsea/connectors/connector_design.py:L133-L133]` |
| S03 | Omitted moment becomes 0 N.m | no detection check exists for an omitted design moment | #3342. `[src/digitalmodel/subsea/connectors/connector_design.py:L134-L134]` |
| S04 | Omitted preload becomes 0 N | Existing exhausted-preload test detects loss of seal, but no detection check exists for omitted design input | #3342. `[src/digitalmodel/subsea/connectors/connector_design.py:L135-L135]` `[tests/subsea/connectors/test_connector_design.py:L86-L104]` |
| S05 | Omitted seating force becomes 0 N | no detection check exists for an omitted seating requirement | #3342. `[src/digitalmodel/subsea/connectors/connector_design.py:L136-L136]` |
| S06 | Omitted seal diameter becomes pipe bore | no detection check exists for applicability to a real seal | #3342. `[src/digitalmodel/subsea/connectors/connector_design.py:L172-L172]` |
| S07 | Default usage factor can become an unqualified acceptance basis | no detection check exists for standards qualification; U1/U3 | issue pending (1), #3342. `[src/digitalmodel/subsea/connectors/connector_design.py:L138-L138]` `[src/digitalmodel/subsea/connectors/connector_design.py:L188-L189]` |
| S08 | Applied compression does not reduce separating demand because of zero clamp | no detection check exists for the intended compression convention | #3342. `[src/digitalmodel/subsea/connectors/connector_design.py:L175-L180]` |
| S09 | Empty notes list is an initial accumulator, not a failed calculation result | C05 exercises note-bearing cases; no detection check exists for interpreting absence of notes as qualification | #3342. `[src/digitalmodel/subsea/connectors/connector_design.py:L103-L103]` `[src/digitalmodel/subsea/connectors/connector_design.py:L171-L171]` |
| S10 | Welded path intentionally returns NaN residual and zero seal utilisation | C05 includes the welded-sentinel assertions; NaN is not a measured residual force | #3342. `[src/digitalmodel/subsea/connectors/connector_design.py:L199-L202]` `[tests/subsea/connectors/test_connector_design.py:L135-L146]` |
| S11 | Exhausted preload produces infinite seal utilisation | C05 includes exhausted-preload rejection | #3342. `[src/digitalmodel/subsea/connectors/connector_design.py:L204-L207]` `[tests/subsea/connectors/test_connector_design.py:L98-L104]` |
| S12 | Nonpositive seating requirement suppresses seal utilisation to zero | no detection check exists for rejecting a negative seating requirement | #3342. `[src/digitalmodel/subsea/connectors/connector_design.py:L208-L211]` |
| S13 | Expansion coefficient is an implicit carbon-steel assumption | C09 checks arithmetic only; no detection check exists for material applicability | #3342. `[src/digitalmodel/subsea/connectors/thermal_expansion.py:L51-L51]` `[src/digitalmodel/subsea/connectors/thermal_expansion.py:L65-L68]` |
| S14 | Thermal modulus is defaulted | C09 checks arithmetic only; no detection check exists for material applicability | #3342. `[src/digitalmodel/subsea/connectors/thermal_expansion.py:L52-L52]` |
| S15 | Thermal restraint defaults to full fixation | C02 rejects out-of-range restraint; C09 checks scaling; no detection check exists for physical restraint | #3342. `[src/digitalmodel/subsea/connectors/thermal_expansion.py:L53-L53]` `[src/digitalmodel/subsea/connectors/thermal_expansion.py:L77-L88]` |
| S16 | Bending modulus is defaulted | no detection check exists for material applicability | #3342. `[src/digitalmodel/subsea/connectors/bending_analysis.py:L39-L39]` |
| S17 | Infinite default allowable makes finite bending stress have zero utilisation | no detection check exists for omitted acceptance stress | #3342. `[src/digitalmodel/subsea/connectors/bending_analysis.py:L40-L40]` `[src/digitalmodel/subsea/connectors/bending_analysis.py:L64-L72]` |
| S18 | Zero allowable returns infinity; negative allowable is not rejected | C02 covers radius only; no detection check exists for negative allowable | #3342. `[src/digitalmodel/subsea/connectors/bending_analysis.py:L64-L66]` |
| S19 | Section and scalar mechanics assume SI without a unit-bearing input type | C08 detects export scaling; no detection check exists for wrongly labelled caller dimensions | #3342. `[src/digitalmodel/subsea/connectors/section_properties.py:L23-L40]` `[src/digitalmodel/subsea/connectors/connector_design.py:L145-L163]` |
| S20 | Custom catalogue entry defaults to an empty governing-check tuple | C05 includes static-entry rejection; no detection check exists for a missing design check list | #2007. `[src/digitalmodel/subsea/connectors/jumper_catalog.py:L26-L33]` |
| S21 | Custom catalogue entry defaults to static (`False`) | C04 rejects static export; C05 includes static fatigue rejection | #2007. `[src/digitalmodel/subsea/connectors/jumper_catalog.py:L33-L33]` `[tests/subsea/connectors/test_fatigue_integration.py:L192-L195]` |
| S22 | Fatigue factor defaults to unity | C07 supplies factors explicitly; no detection check exists for their engineering basis | #2007. `[src/digitalmodel/subsea/connectors/fatigue.py:L70-L70]` |
| S23 | SCF defaults to unity | C03 rejects invalid SCF; C07 checks supplied scaling; no detection check exists for geometry-derived SCF | #2007. `[src/digitalmodel/subsea/connectors/fatigue.py:L71-L71]` |
| S24 | Curve selection defaults to a library class | R2 checks shared-library consistency; no detection check exists for weld-class qualification | #2007. `[src/digitalmodel/subsea/connectors/fatigue.py:L72-L72]` |
| S25 | Environment defaults to air | no detection check exists for environmental applicability | #2007. `[src/digitalmodel/subsea/connectors/fatigue.py:L73-L73]` |
| S26 | Stress conversion assumes Pa input and returns signed MPa | C07 checks synthetic stresses and reversals | #2007. `[src/digitalmodel/subsea/connectors/fatigue.py:L56-L59]` |
| S27 | Real input is converted with `float(value)`; text is rejected before conversion | C04 checks numeric-domain failures; no detection check exists for localized text because no text parser exists | #2007. `[src/digitalmodel/subsea/connectors/orcaflex_export.py:L29-L40]` |
| S28 | Export mass conversion assumes supplied kg/m, excludes fluid contents | C08 checks tonnes/m conversion; no detection check exists for caller double-counting fluid mass | #2007. `[src/digitalmodel/subsea/connectors/orcaflex_export.py:L60-L61]` `[src/digitalmodel/subsea/connectors/orcaflex_export.py:L106-L106]` |
| S29 | Export stiffness conversion assumes N and N.m2; zero EI/GJ are preserved | C08 checks conversion; C05 includes zero-stiffness preservation | #2007. `[src/digitalmodel/subsea/connectors/orcaflex_export.py:L107-L109]` `[tests/subsea/connectors/test_orcaflex_export.py:L183-L187]` |
| S30 | Two EI values are local x then y, with no axis transform | C04 checks two explicit directions; no detection check exists for caller axis mislabelling | #2007. `[src/digitalmodel/subsea/connectors/orcaflex_export.py:L63-L65]` `[src/digitalmodel/subsea/connectors/orcaflex_export.py:L90-L98]` |
| S31 | Basic scalar functions lack comprehensive finite/positive-domain checks; infinite outer diameter can pass `PipeSection` | C03/C04 reject nonfinite section at their boundaries; no detection check exists for all basic scalar domains | #3342. `[src/digitalmodel/subsea/connectors/section_properties.py:L36-L40]` `[src/digitalmodel/subsea/connectors/connector_design.py:L174-L189]` `[src/digitalmodel/subsea/connectors/thermal_expansion.py:L77-L83]` `[tests/subsea/connectors/test_orcaflex_export.py:L190-L196]` |
| S32 | One signed moment fibre is used rather than taking both extreme fibres | no detection check exists for governing-fibre/sign reversal; R1 must not be used as its hand reference | #3342. `[src/digitalmodel/subsea/connectors/connector_design.py:L180-L187]` |
| S33 | Thin-wall approximation only adds a note below a code slenderness threshold | C05 covers the note-bearing section; no detection check exists for quantified thick-wall error | #3342. `[src/digitalmodel/subsea/connectors/connector_design.py:L191-L196]` |

The catalogue label `bending_mbr` does not implement a manufacturer bend-radius limit: `bending_from_radius` compares elastic stress with allowable stress only; no detection check exists for a supplied manufacturer MBR. #3342. `[src/digitalmodel/subsea/connectors/jumper_catalog.py:L43-L53]` `[src/digitalmodel/subsea/connectors/bending_analysis.py:L36-L73]`

The seal illustration document references an image spelling absent from its folder; no detection check exists in section 5 for that document link; issue pending (3). `[docs/domains/subsea/connectors/seals.md:L9-L11]`

Issue discovery retained #486 as the original implementation context, #2007 (still open) as the incomplete integration boundary, #3335 as knowledge-pack consistency follow-up and #3342 as calculation/report qualification follow-up; no production incident is established by these issue references. `[src/digitalmodel/subsea/connectors/__init__.py:L4-L14]`

## 7. Lessons log

| Date | Entry | Lesson / pack disposition | Shared-log entry |
| --- | --- | --- | --- |
| 2026-11-29 | Initial pack | Synthetic cubic-law cases exercise the native counting/damage pipeline without establishing library curve or flexible-layer qualification; section 4 separates them from same-library regression. `[tests/subsea/connectors/test_fatigue_integration.py:L4-L11]` `[tests/subsea/connectors/test_fatigue_integration.py:L33-L51]` | Not assigned; #3335 |
| 2026-11-29 | Initial pack | Structural YAML emission is a fragment; section 1 retains the complete-model boundary. `[src/digitalmodel/subsea/connectors/orcaflex_export.py:L67-L80]` | Not assigned; #2007 |

## 8. Ownership

Proposed clearance roles: engineering calculations quality manager; deputy: engineering calculations deputy quality manager. Producing function: module documentation and calculation maintenance. The maintainer assigns individuals; no individual assignment or completed independent clearance is claimed. Escalate ambiguous standards editions, tolerance changes and missing engineering inputs to the quality manager; cross-family conflicts go to the maintainer. (AQG r0, section 11.)

## 9. Dependencies and implementation inventory

The direct engineering dependency is `digitalmodel.fatigue.assessment`, called by `assess_jumper_fatigue`; bending stress is delegated to `bending_from_radius`, and geometry/catalogue data remain local. `[src/digitalmodel/subsea/connectors/fatigue.py:L16-L22]` `[src/digitalmodel/subsea/connectors/fatigue.py:L95-L106]`

The structural export produces a dictionary consumed by the existing generic schema/builder; the integration test constructs `ProjectInputSpec`, builds it and round-trips YAML without a solver; on main `tests/subsea/connectors/test_orcaflex_line_assembly.py` does the same for line type plus assembled line `[tests/subsea/connectors/test_orcaflex_line_assembly.py:L89-L118]` (main 205ab782a). No qualified solver version or dataset is supplied by this fragment. `[src/digitalmodel/subsea/connectors/orcaflex_export.py:L4-L10]` `[src/digitalmodel/subsea/connectors/orcaflex_export.py:L67-L76]` `[tests/subsea/connectors/test_orcaflex_export.py:L70-L94]`

### A8 family selection and exact search

The historical MAP contains one family with rows inside this package: `sn-curves-and-miner-damage`, with one in-package row, `fatigue.py:assess_jumper_fatigue`, classified as a caller of the shared assessment. It is therefore the sole counted family; no tie-break is needed. `[docs/registry/implementation-map.yaml:L19862-L19873]`

All three `search_signals` are used exactly as stored, with case-sensitive Python `re`; none matches `subsea/connectors` case-insensitively, so no signal is excluded. The algorithm signal finds lines 72, 75, 86 and 100 of `fatigue.py`; the vocabulary signal finds zero lines; the constants/keys signal finds lines 72, 86 and 100. All seven signal-line hits belong to the single mapped function. `[docs/registry/implementation-map.yaml:L16810-L16812]` `[src/digitalmodel/subsea/connectors/fatigue.py:L62-L106]`

The enclosing definition constructs an input and delegates to `assess_fatigue`; it contains no additional cycle-counting or damage algorithm. Further second implementations found inside the package: 0; A8 counted-family threshold: at most 1; result: PASS. `[src/digitalmodel/subsea/connectors/fatigue.py:L95-L106]`

Reproduction procedure:

```text
Read families from implementation-map.yaml at MAP with a YAML parser.
Select every family with an implementations[].path inside the header package.
Sort by descending in-package row count, preserving map order on ties; take 3.
For each stored pattern, omit only re.search(pattern, 'subsea/connectors', re.I).
Search every package .py line at BASE with re.search(pattern, line).
Assign each hit to its narrowest enclosing AST function/class, else module scope.
Inspect computation versus delegation and compare sections 3 and 9.
```

### Complete historical family inventory

The table enumerates all 392 implementation records of the counted family, including records outside the package and under `scripts/`. Each unique MAP locator identifies the original path, symbol and recorded classification; the table uses those locators as the implementation identifiers rather than copying historical discovery names. The recorded classifications are inventory metadata, not independent engineering qualification at BASE. `[docs/registry/implementation-map.yaml:L16814-L20948]`

| Family record (map order) | Recorded relation | Implementation identifier at MAP |
| --- | --- | --- |
| 1 | independent | `[docs/registry/implementation-map.yaml:L16814-L16823]` |
| 2 | independent | `[docs/registry/implementation-map.yaml:L16824-L16833]` |
| 3 | independent | `[docs/registry/implementation-map.yaml:L16834-L16843]` |
| 4 | independent | `[docs/registry/implementation-map.yaml:L16844-L16853]` |
| 5 | independent | `[docs/registry/implementation-map.yaml:L16854-L16867]` |
| 6 | example | `[docs/registry/implementation-map.yaml:L16868-L16879]` |
| 7 | example | `[docs/registry/implementation-map.yaml:L16880-L16889]` |
| 8 | example | `[docs/registry/implementation-map.yaml:L16890-L16899]` |
| 9 | example | `[docs/registry/implementation-map.yaml:L16900-L16909]` |
| 10 | example | `[docs/registry/implementation-map.yaml:L16910-L16919]` |
| 11 | example | `[docs/registry/implementation-map.yaml:L16920-L16929]` |
| 12 | example | `[docs/registry/implementation-map.yaml:L16930-L16945]` |
| 13 | example | `[docs/registry/implementation-map.yaml:L16946-L16955]` |
| 14 | example | `[docs/registry/implementation-map.yaml:L16956-L16965]` |
| 15 | example | `[docs/registry/implementation-map.yaml:L16966-L16975]` |
| 16 | example | `[docs/registry/implementation-map.yaml:L16976-L16985]` |
| 17 | example | `[docs/registry/implementation-map.yaml:L16986-L16995]` |
| 18 | example | `[docs/registry/implementation-map.yaml:L16996-L17005]` |
| 19 | example | `[docs/registry/implementation-map.yaml:L17006-L17015]` |
| 20 | example | `[docs/registry/implementation-map.yaml:L17016-L17025]` |
| 21 | example | `[docs/registry/implementation-map.yaml:L17026-L17035]` |
| 22 | example | `[docs/registry/implementation-map.yaml:L17036-L17045]` |
| 23 | example | `[docs/registry/implementation-map.yaml:L17046-L17055]` |
| 24 | example | `[docs/registry/implementation-map.yaml:L17056-L17065]` |
| 25 | example | `[docs/registry/implementation-map.yaml:L17066-L17075]` |
| 26 | example | `[docs/registry/implementation-map.yaml:L17076-L17085]` |
| 27 | example | `[docs/registry/implementation-map.yaml:L17086-L17095]` |
| 28 | example | `[docs/registry/implementation-map.yaml:L17096-L17112]` |
| 29 | example | `[docs/registry/implementation-map.yaml:L17113-L17122]` |
| 30 | example | `[docs/registry/implementation-map.yaml:L17123-L17132]` |
| 31 | example | `[docs/registry/implementation-map.yaml:L17133-L17145]` |
| 32 | independent | `[docs/registry/implementation-map.yaml:L17146-L17154]` |
| 33 | independent | `[docs/registry/implementation-map.yaml:L17155-L17163]` |
| 34 | independent | `[docs/registry/implementation-map.yaml:L17164-L17173]` |
| 35 | independent | `[docs/registry/implementation-map.yaml:L17174-L17183]` |
| 36 | independent | `[docs/registry/implementation-map.yaml:L17184-L17193]` |
| 37 | independent | `[docs/registry/implementation-map.yaml:L17194-L17203]` |
| 38 | independent | `[docs/registry/implementation-map.yaml:L17204-L17213]` |
| 39 | independent | `[docs/registry/implementation-map.yaml:L17214-L17223]` |
| 40 | independent | `[docs/registry/implementation-map.yaml:L17224-L17235]` |
| 41 | independent | `[docs/registry/implementation-map.yaml:L17236-L17246]` |
| 42 | independent | `[docs/registry/implementation-map.yaml:L17247-L17256]` |
| 43 | independent | `[docs/registry/implementation-map.yaml:L17257-L17268]` |
| 44 | independent | `[docs/registry/implementation-map.yaml:L17269-L17280]` |
| 45 | independent | `[docs/registry/implementation-map.yaml:L17281-L17290]` |
| 46 | independent | `[docs/registry/implementation-map.yaml:L17291-L17300]` |
| 47 | independent | `[docs/registry/implementation-map.yaml:L17301-L17310]` |
| 48 | independent | `[docs/registry/implementation-map.yaml:L17311-L17320]` |
| 49 | independent | `[docs/registry/implementation-map.yaml:L17321-L17330]` |
| 50 | independent | `[docs/registry/implementation-map.yaml:L17331-L17339]` |
| 51 | independent | `[docs/registry/implementation-map.yaml:L17340-L17349]` |
| 52 | independent | `[docs/registry/implementation-map.yaml:L17350-L17359]` |
| 53 | independent | `[docs/registry/implementation-map.yaml:L17360-L17371]` |
| 54 | independent | `[docs/registry/implementation-map.yaml:L17372-L17381]` |
| 55 | independent | `[docs/registry/implementation-map.yaml:L17382-L17391]` |
| 56 | independent | `[docs/registry/implementation-map.yaml:L17392-L17401]` |
| 57 | independent | `[docs/registry/implementation-map.yaml:L17402-L17411]` |
| 58 | independent | `[docs/registry/implementation-map.yaml:L17412-L17423]` |
| 59 | caller | `[docs/registry/implementation-map.yaml:L17424-L17441]` |
| 60 | independent | `[docs/registry/implementation-map.yaml:L17442-L17454]` |
| 61 | independent | `[docs/registry/implementation-map.yaml:L17455-L17464]` |
| 62 | independent | `[docs/registry/implementation-map.yaml:L17465-L17474]` |
| 63 | independent | `[docs/registry/implementation-map.yaml:L17475-L17488]` |
| 64 | independent | `[docs/registry/implementation-map.yaml:L17489-L17497]` |
| 65 | independent | `[docs/registry/implementation-map.yaml:L17498-L17507]` |
| 66 | independent | `[docs/registry/implementation-map.yaml:L17508-L17517]` |
| 67 | independent | `[docs/registry/implementation-map.yaml:L17518-L17527]` |
| 68 | independent | `[docs/registry/implementation-map.yaml:L17528-L17537]` |
| 69 | independent | `[docs/registry/implementation-map.yaml:L17538-L17547]` |
| 70 | independent | `[docs/registry/implementation-map.yaml:L17548-L17557]` |
| 71 | independent | `[docs/registry/implementation-map.yaml:L17558-L17567]` |
| 72 | independent | `[docs/registry/implementation-map.yaml:L17568-L17577]` |
| 73 | independent | `[docs/registry/implementation-map.yaml:L17578-L17587]` |
| 74 | independent | `[docs/registry/implementation-map.yaml:L17588-L17599]` |
| 75 | independent | `[docs/registry/implementation-map.yaml:L17600-L17609]` |
| 76 | independent | `[docs/registry/implementation-map.yaml:L17610-L17621]` |
| 77 | independent | `[docs/registry/implementation-map.yaml:L17622-L17631]` |
| 78 | independent | `[docs/registry/implementation-map.yaml:L17632-L17643]` |
| 79 | independent | `[docs/registry/implementation-map.yaml:L17644-L17653]` |
| 80 | independent | `[docs/registry/implementation-map.yaml:L17654-L17666]` |
| 81 | independent | `[docs/registry/implementation-map.yaml:L17667-L17676]` |
| 82 | caller | `[docs/registry/implementation-map.yaml:L17677-L17688]` |
| 83 | caller | `[docs/registry/implementation-map.yaml:L17689-L17699]` |
| 84 | wrapper | `[docs/registry/implementation-map.yaml:L17700-L17711]` |
| 85 | wrapper | `[docs/registry/implementation-map.yaml:L17712-L17723]` |
| 86 | wrapper | `[docs/registry/implementation-map.yaml:L17724-L17735]` |
| 87 | independent | `[docs/registry/implementation-map.yaml:L17736-L17745]` |
| 88 | caller | `[docs/registry/implementation-map.yaml:L17746-L17756]` |
| 89 | independent | `[docs/registry/implementation-map.yaml:L17757-L17766]` |
| 90 | independent | `[docs/registry/implementation-map.yaml:L17767-L17776]` |
| 91 | independent | `[docs/registry/implementation-map.yaml:L17777-L17786]` |
| 92 | independent | `[docs/registry/implementation-map.yaml:L17787-L17796]` |
| 93 | independent | `[docs/registry/implementation-map.yaml:L17797-L17808]` |
| 94 | independent | `[docs/registry/implementation-map.yaml:L17809-L17819]` |
| 95 | independent | `[docs/registry/implementation-map.yaml:L17820-L17830]` |
| 96 | caller | `[docs/registry/implementation-map.yaml:L17831-L17841]` |
| 97 | independent | `[docs/registry/implementation-map.yaml:L17842-L17851]` |
| 98 | independent | `[docs/registry/implementation-map.yaml:L17852-L17861]` |
| 99 | independent | `[docs/registry/implementation-map.yaml:L17862-L17872]` |
| 100 | caller | `[docs/registry/implementation-map.yaml:L17873-L17883]` |
| 101 | independent | `[docs/registry/implementation-map.yaml:L17884-L17893]` |
| 102 | independent | `[docs/registry/implementation-map.yaml:L17894-L17904]` |
| 103 | independent | `[docs/registry/implementation-map.yaml:L17905-L17914]` |
| 104 | independent | `[docs/registry/implementation-map.yaml:L17915-L17925]` |
| 105 | caller | `[docs/registry/implementation-map.yaml:L17926-L17936]` |
| 106 | independent | `[docs/registry/implementation-map.yaml:L17937-L17946]` |
| 107 | independent | `[docs/registry/implementation-map.yaml:L17947-L17956]` |
| 108 | independent | `[docs/registry/implementation-map.yaml:L17957-L17966]` |
| 109 | caller | `[docs/registry/implementation-map.yaml:L17967-L17978]` |
| 110 | independent | `[docs/registry/implementation-map.yaml:L17979-L17988]` |
| 111 | independent | `[docs/registry/implementation-map.yaml:L17989-L17998]` |
| 112 | wrapper | `[docs/registry/implementation-map.yaml:L17999-L18010]` |
| 113 | wrapper | `[docs/registry/implementation-map.yaml:L18011-L18023]` |
| 114 | independent | `[docs/registry/implementation-map.yaml:L18024-L18033]` |
| 115 | independent | `[docs/registry/implementation-map.yaml:L18034-L18043]` |
| 116 | independent | `[docs/registry/implementation-map.yaml:L18044-L18054]` |
| 117 | independent | `[docs/registry/implementation-map.yaml:L18055-L18064]` |
| 118 | independent | `[docs/registry/implementation-map.yaml:L18065-L18074]` |
| 119 | independent | `[docs/registry/implementation-map.yaml:L18075-L18084]` |
| 120 | caller | `[docs/registry/implementation-map.yaml:L18085-L18102]` |
| 121 | independent | `[docs/registry/implementation-map.yaml:L18103-L18112]` |
| 122 | independent | `[docs/registry/implementation-map.yaml:L18113-L18122]` |
| 123 | independent | `[docs/registry/implementation-map.yaml:L18123-L18132]` |
| 124 | independent | `[docs/registry/implementation-map.yaml:L18133-L18144]` |
| 125 | independent | `[docs/registry/implementation-map.yaml:L18145-L18154]` |
| 126 | caller | `[docs/registry/implementation-map.yaml:L18155-L18167]` |
| 127 | independent | `[docs/registry/implementation-map.yaml:L18168-L18177]` |
| 128 | independent | `[docs/registry/implementation-map.yaml:L18178-L18187]` |
| 129 | independent | `[docs/registry/implementation-map.yaml:L18188-L18200]` |
| 130 | independent | `[docs/registry/implementation-map.yaml:L18201-L18210]` |
| 131 | independent | `[docs/registry/implementation-map.yaml:L18211-L18220]` |
| 132 | wrapper | `[docs/registry/implementation-map.yaml:L18221-L18232]` |
| 133 | independent | `[docs/registry/implementation-map.yaml:L18233-L18244]` |
| 134 | wrapper | `[docs/registry/implementation-map.yaml:L18245-L18256]` |
| 135 | independent | `[docs/registry/implementation-map.yaml:L18257-L18266]` |
| 136 | independent | `[docs/registry/implementation-map.yaml:L18267-L18276]` |
| 137 | independent | `[docs/registry/implementation-map.yaml:L18277-L18286]` |
| 138 | independent | `[docs/registry/implementation-map.yaml:L18287-L18296]` |
| 139 | independent | `[docs/registry/implementation-map.yaml:L18297-L18306]` |
| 140 | independent | `[docs/registry/implementation-map.yaml:L18307-L18316]` |
| 141 | independent | `[docs/registry/implementation-map.yaml:L18317-L18326]` |
| 142 | independent | `[docs/registry/implementation-map.yaml:L18327-L18336]` |
| 143 | independent | `[docs/registry/implementation-map.yaml:L18337-L18346]` |
| 144 | independent | `[docs/registry/implementation-map.yaml:L18347-L18356]` |
| 145 | independent | `[docs/registry/implementation-map.yaml:L18357-L18366]` |
| 146 | independent | `[docs/registry/implementation-map.yaml:L18367-L18376]` |
| 147 | independent | `[docs/registry/implementation-map.yaml:L18377-L18386]` |
| 148 | independent | `[docs/registry/implementation-map.yaml:L18387-L18396]` |
| 149 | caller | `[docs/registry/implementation-map.yaml:L18397-L18410]` |
| 150 | independent | `[docs/registry/implementation-map.yaml:L18411-L18421]` |
| 151 | independent | `[docs/registry/implementation-map.yaml:L18422-L18431]` |
| 152 | independent | `[docs/registry/implementation-map.yaml:L18432-L18441]` |
| 153 | independent | `[docs/registry/implementation-map.yaml:L18442-L18452]` |
| 154 | independent | `[docs/registry/implementation-map.yaml:L18453-L18462]` |
| 155 | independent | `[docs/registry/implementation-map.yaml:L18463-L18472]` |
| 156 | independent | `[docs/registry/implementation-map.yaml:L18473-L18481]` |
| 157 | caller | `[docs/registry/implementation-map.yaml:L18482-L18493]` |
| 158 | independent | `[docs/registry/implementation-map.yaml:L18494-L18503]` |
| 159 | caller | `[docs/registry/implementation-map.yaml:L18504-L18515]` |
| 160 | independent | `[docs/registry/implementation-map.yaml:L18516-L18526]` |
| 161 | independent | `[docs/registry/implementation-map.yaml:L18527-L18536]` |
| 162 | independent | `[docs/registry/implementation-map.yaml:L18537-L18546]` |
| 163 | independent | `[docs/registry/implementation-map.yaml:L18547-L18556]` |
| 164 | independent | `[docs/registry/implementation-map.yaml:L18557-L18566]` |
| 165 | independent | `[docs/registry/implementation-map.yaml:L18567-L18576]` |
| 166 | independent | `[docs/registry/implementation-map.yaml:L18577-L18586]` |
| 167 | independent | `[docs/registry/implementation-map.yaml:L18587-L18596]` |
| 168 | independent | `[docs/registry/implementation-map.yaml:L18597-L18606]` |
| 169 | independent | `[docs/registry/implementation-map.yaml:L18607-L18616]` |
| 170 | independent | `[docs/registry/implementation-map.yaml:L18617-L18632]` |
| 171 | independent | `[docs/registry/implementation-map.yaml:L18633-L18644]` |
| 172 | independent | `[docs/registry/implementation-map.yaml:L18645-L18655]` |
| 173 | independent | `[docs/registry/implementation-map.yaml:L18656-L18666]` |
| 174 | independent | `[docs/registry/implementation-map.yaml:L18667-L18676]` |
| 175 | independent | `[docs/registry/implementation-map.yaml:L18677-L18686]` |
| 176 | independent | `[docs/registry/implementation-map.yaml:L18687-L18696]` |
| 177 | independent | `[docs/registry/implementation-map.yaml:L18697-L18706]` |
| 178 | independent | `[docs/registry/implementation-map.yaml:L18707-L18716]` |
| 179 | independent | `[docs/registry/implementation-map.yaml:L18717-L18726]` |
| 180 | independent | `[docs/registry/implementation-map.yaml:L18727-L18739]` |
| 181 | independent | `[docs/registry/implementation-map.yaml:L18740-L18749]` |
| 182 | independent | `[docs/registry/implementation-map.yaml:L18750-L18759]` |
| 183 | independent | `[docs/registry/implementation-map.yaml:L18760-L18769]` |
| 184 | independent | `[docs/registry/implementation-map.yaml:L18770-L18779]` |
| 185 | independent | `[docs/registry/implementation-map.yaml:L18780-L18789]` |
| 186 | independent | `[docs/registry/implementation-map.yaml:L18790-L18799]` |
| 187 | independent | `[docs/registry/implementation-map.yaml:L18800-L18809]` |
| 188 | independent | `[docs/registry/implementation-map.yaml:L18810-L18819]` |
| 189 | independent | `[docs/registry/implementation-map.yaml:L18820-L18829]` |
| 190 | independent | `[docs/registry/implementation-map.yaml:L18830-L18839]` |
| 191 | copy | `[docs/registry/implementation-map.yaml:L18840-L18849]` |
| 192 | independent | `[docs/registry/implementation-map.yaml:L18850-L18861]` |
| 193 | independent | `[docs/registry/implementation-map.yaml:L18862-L18871]` |
| 194 | independent | `[docs/registry/implementation-map.yaml:L18872-L18881]` |
| 195 | caller | `[docs/registry/implementation-map.yaml:L18882-L18893]` |
| 196 | independent | `[docs/registry/implementation-map.yaml:L18894-L18903]` |
| 197 | caller | `[docs/registry/implementation-map.yaml:L18904-L18917]` |
| 198 | independent | `[docs/registry/implementation-map.yaml:L18918-L18927]` |
| 199 | independent | `[docs/registry/implementation-map.yaml:L18928-L18936]` |
| 200 | wrapper | `[docs/registry/implementation-map.yaml:L18937-L18947]` |
| 201 | independent | `[docs/registry/implementation-map.yaml:L18948-L18957]` |
| 202 | independent | `[docs/registry/implementation-map.yaml:L18958-L18967]` |
| 203 | independent | `[docs/registry/implementation-map.yaml:L18968-L18979]` |
| 204 | independent | `[docs/registry/implementation-map.yaml:L18980-L18989]` |
| 205 | independent | `[docs/registry/implementation-map.yaml:L18990-L18999]` |
| 206 | independent | `[docs/registry/implementation-map.yaml:L19000-L19009]` |
| 207 | independent | `[docs/registry/implementation-map.yaml:L19010-L19019]` |
| 208 | independent | `[docs/registry/implementation-map.yaml:L19020-L19029]` |
| 209 | independent | `[docs/registry/implementation-map.yaml:L19030-L19039]` |
| 210 | independent | `[docs/registry/implementation-map.yaml:L19040-L19048]` |
| 211 | independent | `[docs/registry/implementation-map.yaml:L19049-L19060]` |
| 212 | independent | `[docs/registry/implementation-map.yaml:L19061-L19070]` |
| 213 | independent | `[docs/registry/implementation-map.yaml:L19071-L19080]` |
| 214 | wrapper | `[docs/registry/implementation-map.yaml:L19081-L19094]` |
| 215 | independent | `[docs/registry/implementation-map.yaml:L19095-L19104]` |
| 216 | independent | `[docs/registry/implementation-map.yaml:L19105-L19114]` |
| 217 | independent | `[docs/registry/implementation-map.yaml:L19115-L19124]` |
| 218 | independent | `[docs/registry/implementation-map.yaml:L19125-L19134]` |
| 219 | independent | `[docs/registry/implementation-map.yaml:L19135-L19144]` |
| 220 | independent | `[docs/registry/implementation-map.yaml:L19145-L19154]` |
| 221 | independent | `[docs/registry/implementation-map.yaml:L19155-L19164]` |
| 222 | independent | `[docs/registry/implementation-map.yaml:L19165-L19174]` |
| 223 | independent | `[docs/registry/implementation-map.yaml:L19175-L19183]` |
| 224 | independent | `[docs/registry/implementation-map.yaml:L19184-L19193]` |
| 225 | independent | `[docs/registry/implementation-map.yaml:L19194-L19203]` |
| 226 | independent | `[docs/registry/implementation-map.yaml:L19204-L19213]` |
| 227 | independent | `[docs/registry/implementation-map.yaml:L19214-L19223]` |
| 228 | independent | `[docs/registry/implementation-map.yaml:L19224-L19233]` |
| 229 | independent | `[docs/registry/implementation-map.yaml:L19234-L19243]` |
| 230 | independent | `[docs/registry/implementation-map.yaml:L19244-L19253]` |
| 231 | independent | `[docs/registry/implementation-map.yaml:L19254-L19263]` |
| 232 | independent | `[docs/registry/implementation-map.yaml:L19264-L19272]` |
| 233 | caller | `[docs/registry/implementation-map.yaml:L19273-L19284]` |
| 234 | independent | `[docs/registry/implementation-map.yaml:L19285-L19294]` |
| 235 | caller | `[docs/registry/implementation-map.yaml:L19295-L19306]` |
| 236 | independent | `[docs/registry/implementation-map.yaml:L19307-L19316]` |
| 237 | independent | `[docs/registry/implementation-map.yaml:L19317-L19326]` |
| 238 | independent | `[docs/registry/implementation-map.yaml:L19327-L19336]` |
| 239 | independent | `[docs/registry/implementation-map.yaml:L19337-L19348]` |
| 240 | independent | `[docs/registry/implementation-map.yaml:L19349-L19358]` |
| 241 | independent | `[docs/registry/implementation-map.yaml:L19359-L19367]` |
| 242 | independent | `[docs/registry/implementation-map.yaml:L19368-L19377]` |
| 243 | independent | `[docs/registry/implementation-map.yaml:L19378-L19387]` |
| 244 | independent | `[docs/registry/implementation-map.yaml:L19388-L19397]` |
| 245 | independent | `[docs/registry/implementation-map.yaml:L19398-L19407]` |
| 246 | independent | `[docs/registry/implementation-map.yaml:L19408-L19417]` |
| 247 | independent | `[docs/registry/implementation-map.yaml:L19418-L19427]` |
| 248 | independent | `[docs/registry/implementation-map.yaml:L19428-L19437]` |
| 249 | independent | `[docs/registry/implementation-map.yaml:L19438-L19447]` |
| 250 | independent | `[docs/registry/implementation-map.yaml:L19448-L19457]` |
| 251 | independent | `[docs/registry/implementation-map.yaml:L19458-L19467]` |
| 252 | independent | `[docs/registry/implementation-map.yaml:L19468-L19477]` |
| 253 | independent | `[docs/registry/implementation-map.yaml:L19478-L19487]` |
| 254 | independent | `[docs/registry/implementation-map.yaml:L19488-L19497]` |
| 255 | independent | `[docs/registry/implementation-map.yaml:L19498-L19507]` |
| 256 | caller | `[docs/registry/implementation-map.yaml:L19508-L19520]` |
| 257 | caller | `[docs/registry/implementation-map.yaml:L19521-L19533]` |
| 258 | caller | `[docs/registry/implementation-map.yaml:L19534-L19546]` |
| 259 | independent | `[docs/registry/implementation-map.yaml:L19547-L19556]` |
| 260 | independent | `[docs/registry/implementation-map.yaml:L19557-L19568]` |
| 261 | independent | `[docs/registry/implementation-map.yaml:L19569-L19578]` |
| 262 | independent | `[docs/registry/implementation-map.yaml:L19579-L19588]` |
| 263 | independent | `[docs/registry/implementation-map.yaml:L19589-L19598]` |
| 264 | independent | `[docs/registry/implementation-map.yaml:L19599-L19608]` |
| 265 | independent | `[docs/registry/implementation-map.yaml:L19609-L19617]` |
| 266 | independent | `[docs/registry/implementation-map.yaml:L19618-L19627]` |
| 267 | independent | `[docs/registry/implementation-map.yaml:L19628-L19637]` |
| 268 | independent | `[docs/registry/implementation-map.yaml:L19638-L19647]` |
| 269 | independent | `[docs/registry/implementation-map.yaml:L19648-L19659]` |
| 270 | independent | `[docs/registry/implementation-map.yaml:L19660-L19669]` |
| 271 | independent | `[docs/registry/implementation-map.yaml:L19670-L19679]` |
| 272 | independent | `[docs/registry/implementation-map.yaml:L19680-L19688]` |
| 273 | independent | `[docs/registry/implementation-map.yaml:L19689-L19698]` |
| 274 | independent | `[docs/registry/implementation-map.yaml:L19699-L19708]` |
| 275 | independent | `[docs/registry/implementation-map.yaml:L19709-L19718]` |
| 276 | independent | `[docs/registry/implementation-map.yaml:L19719-L19727]` |
| 277 | caller | `[docs/registry/implementation-map.yaml:L19728-L19739]` |
| 278 | independent | `[docs/registry/implementation-map.yaml:L19740-L19749]` |
| 279 | independent | `[docs/registry/implementation-map.yaml:L19750-L19759]` |
| 280 | independent | `[docs/registry/implementation-map.yaml:L19760-L19769]` |
| 281 | independent | `[docs/registry/implementation-map.yaml:L19770-L19779]` |
| 282 | independent | `[docs/registry/implementation-map.yaml:L19780-L19791]` |
| 283 | independent | `[docs/registry/implementation-map.yaml:L19792-L19801]` |
| 284 | independent | `[docs/registry/implementation-map.yaml:L19802-L19811]` |
| 285 | independent | `[docs/registry/implementation-map.yaml:L19812-L19821]` |
| 286 | independent | `[docs/registry/implementation-map.yaml:L19822-L19831]` |
| 287 | independent | `[docs/registry/implementation-map.yaml:L19832-L19841]` |
| 288 | independent | `[docs/registry/implementation-map.yaml:L19842-L19851]` |
| 289 | independent | `[docs/registry/implementation-map.yaml:L19852-L19861]` |
| 290 | caller | `[docs/registry/implementation-map.yaml:L19862-L19873]` |
| 291 | independent | `[docs/registry/implementation-map.yaml:L19874-L19883]` |
| 292 | independent | `[docs/registry/implementation-map.yaml:L19884-L19895]` |
| 293 | caller | `[docs/registry/implementation-map.yaml:L19896-L19907]` |
| 294 | independent | `[docs/registry/implementation-map.yaml:L19908-L19917]` |
| 295 | independent | `[docs/registry/implementation-map.yaml:L19918-L19927]` |
| 296 | independent | `[docs/registry/implementation-map.yaml:L19928-L19940]` |
| 297 | caller | `[docs/registry/implementation-map.yaml:L19941-L19952]` |
| 298 | independent | `[docs/registry/implementation-map.yaml:L19953-L19962]` |
| 299 | independent | `[docs/registry/implementation-map.yaml:L19963-L19976]` |
| 300 | independent | `[docs/registry/implementation-map.yaml:L19977-L19987]` |
| 301 | independent | `[docs/registry/implementation-map.yaml:L19988-L19997]` |
| 302 | independent | `[docs/registry/implementation-map.yaml:L19998-L20007]` |
| 303 | test_helper | `[docs/registry/implementation-map.yaml:L20008-L20017]` |
| 304 | test_helper | `[docs/registry/implementation-map.yaml:L20018-L20029]` |
| 305 | test_helper | `[docs/registry/implementation-map.yaml:L20030-L20039]` |
| 306 | test_helper | `[docs/registry/implementation-map.yaml:L20040-L20049]` |
| 307 | test_helper | `[docs/registry/implementation-map.yaml:L20050-L20061]` |
| 308 | test_helper | `[docs/registry/implementation-map.yaml:L20062-L20071]` |
| 309 | test_helper | `[docs/registry/implementation-map.yaml:L20072-L20081]` |
| 310 | test_helper | `[docs/registry/implementation-map.yaml:L20082-L20095]` |
| 311 | test_helper | `[docs/registry/implementation-map.yaml:L20096-L20105]` |
| 312 | test_helper | `[docs/registry/implementation-map.yaml:L20106-L20115]` |
| 313 | test_helper | `[docs/registry/implementation-map.yaml:L20116-L20125]` |
| 314 | test_helper | `[docs/registry/implementation-map.yaml:L20126-L20135]` |
| 315 | test_helper | `[docs/registry/implementation-map.yaml:L20136-L20145]` |
| 316 | test_helper | `[docs/registry/implementation-map.yaml:L20146-L20156]` |
| 317 | test_helper | `[docs/registry/implementation-map.yaml:L20157-L20166]` |
| 318 | test_helper | `[docs/registry/implementation-map.yaml:L20167-L20176]` |
| 319 | test_helper | `[docs/registry/implementation-map.yaml:L20177-L20188]` |
| 320 | test_helper | `[docs/registry/implementation-map.yaml:L20189-L20198]` |
| 321 | test_helper | `[docs/registry/implementation-map.yaml:L20199-L20209]` |
| 322 | test_helper | `[docs/registry/implementation-map.yaml:L20210-L20219]` |
| 323 | test_helper | `[docs/registry/implementation-map.yaml:L20220-L20232]` |
| 324 | test_helper | `[docs/registry/implementation-map.yaml:L20233-L20242]` |
| 325 | test_helper | `[docs/registry/implementation-map.yaml:L20243-L20252]` |
| 326 | test_helper | `[docs/registry/implementation-map.yaml:L20253-L20263]` |
| 327 | test_helper | `[docs/registry/implementation-map.yaml:L20264-L20274]` |
| 328 | test_helper | `[docs/registry/implementation-map.yaml:L20275-L20284]` |
| 329 | test_helper | `[docs/registry/implementation-map.yaml:L20285-L20294]` |
| 330 | test_helper | `[docs/registry/implementation-map.yaml:L20295-L20304]` |
| 331 | test_helper | `[docs/registry/implementation-map.yaml:L20305-L20314]` |
| 332 | test_helper | `[docs/registry/implementation-map.yaml:L20315-L20324]` |
| 333 | test_helper | `[docs/registry/implementation-map.yaml:L20325-L20334]` |
| 334 | test_helper | `[docs/registry/implementation-map.yaml:L20335-L20344]` |
| 335 | test_helper | `[docs/registry/implementation-map.yaml:L20345-L20354]` |
| 336 | test_helper | `[docs/registry/implementation-map.yaml:L20355-L20364]` |
| 337 | test_helper | `[docs/registry/implementation-map.yaml:L20365-L20373]` |
| 338 | test_helper | `[docs/registry/implementation-map.yaml:L20374-L20383]` |
| 339 | test_helper | `[docs/registry/implementation-map.yaml:L20384-L20395]` |
| 340 | test_helper | `[docs/registry/implementation-map.yaml:L20396-L20405]` |
| 341 | test_helper | `[docs/registry/implementation-map.yaml:L20406-L20415]` |
| 342 | test_helper | `[docs/registry/implementation-map.yaml:L20416-L20425]` |
| 343 | test_helper | `[docs/registry/implementation-map.yaml:L20426-L20437]` |
| 344 | test_helper | `[docs/registry/implementation-map.yaml:L20438-L20452]` |
| 345 | test_helper | `[docs/registry/implementation-map.yaml:L20453-L20462]` |
| 346 | test_helper | `[docs/registry/implementation-map.yaml:L20463-L20472]` |
| 347 | test_helper | `[docs/registry/implementation-map.yaml:L20473-L20482]` |
| 348 | test_helper | `[docs/registry/implementation-map.yaml:L20483-L20492]` |
| 349 | test_helper | `[docs/registry/implementation-map.yaml:L20493-L20502]` |
| 350 | test_helper | `[docs/registry/implementation-map.yaml:L20503-L20512]` |
| 351 | test_helper | `[docs/registry/implementation-map.yaml:L20513-L20522]` |
| 352 | test_helper | `[docs/registry/implementation-map.yaml:L20523-L20532]` |
| 353 | test_helper | `[docs/registry/implementation-map.yaml:L20533-L20542]` |
| 354 | test_helper | `[docs/registry/implementation-map.yaml:L20543-L20552]` |
| 355 | test_helper | `[docs/registry/implementation-map.yaml:L20553-L20562]` |
| 356 | test_helper | `[docs/registry/implementation-map.yaml:L20563-L20574]` |
| 357 | test_helper | `[docs/registry/implementation-map.yaml:L20575-L20584]` |
| 358 | test_helper | `[docs/registry/implementation-map.yaml:L20585-L20594]` |
| 359 | test_helper | `[docs/registry/implementation-map.yaml:L20595-L20604]` |
| 360 | test_helper | `[docs/registry/implementation-map.yaml:L20605-L20616]` |
| 361 | test_helper | `[docs/registry/implementation-map.yaml:L20617-L20626]` |
| 362 | test_helper | `[docs/registry/implementation-map.yaml:L20627-L20636]` |
| 363 | test_helper | `[docs/registry/implementation-map.yaml:L20637-L20646]` |
| 364 | test_helper | `[docs/registry/implementation-map.yaml:L20647-L20656]` |
| 365 | test_helper | `[docs/registry/implementation-map.yaml:L20657-L20666]` |
| 366 | test_helper | `[docs/registry/implementation-map.yaml:L20667-L20676]` |
| 367 | test_helper | `[docs/registry/implementation-map.yaml:L20677-L20686]` |
| 368 | test_helper | `[docs/registry/implementation-map.yaml:L20687-L20696]` |
| 369 | test_helper | `[docs/registry/implementation-map.yaml:L20697-L20706]` |
| 370 | test_helper | `[docs/registry/implementation-map.yaml:L20707-L20716]` |
| 371 | test_helper | `[docs/registry/implementation-map.yaml:L20717-L20727]` |
| 372 | test_helper | `[docs/registry/implementation-map.yaml:L20728-L20738]` |
| 373 | test_helper | `[docs/registry/implementation-map.yaml:L20739-L20748]` |
| 374 | test_helper | `[docs/registry/implementation-map.yaml:L20749-L20758]` |
| 375 | test_helper | `[docs/registry/implementation-map.yaml:L20759-L20768]` |
| 376 | test_helper | `[docs/registry/implementation-map.yaml:L20769-L20778]` |
| 377 | test_helper | `[docs/registry/implementation-map.yaml:L20779-L20788]` |
| 378 | test_helper | `[docs/registry/implementation-map.yaml:L20789-L20800]` |
| 379 | test_helper | `[docs/registry/implementation-map.yaml:L20801-L20810]` |
| 380 | test_helper | `[docs/registry/implementation-map.yaml:L20811-L20820]` |
| 381 | test_helper | `[docs/registry/implementation-map.yaml:L20821-L20831]` |
| 382 | test_helper | `[docs/registry/implementation-map.yaml:L20832-L20841]` |
| 383 | test_helper | `[docs/registry/implementation-map.yaml:L20842-L20853]` |
| 384 | test_helper | `[docs/registry/implementation-map.yaml:L20854-L20864]` |
| 385 | test_helper | `[docs/registry/implementation-map.yaml:L20865-L20875]` |
| 386 | test_helper | `[docs/registry/implementation-map.yaml:L20876-L20886]` |
| 387 | independent | `[docs/registry/implementation-map.yaml:L20887-L20897]` |
| 388 | independent | `[docs/registry/implementation-map.yaml:L20898-L20907]` |
| 389 | independent | `[docs/registry/implementation-map.yaml:L20908-L20917]` |
| 390 | independent | `[docs/registry/implementation-map.yaml:L20918-L20928]` |
| 391 | independent | `[docs/registry/implementation-map.yaml:L20929-L20938]` |
| 392 | independent | `[docs/registry/implementation-map.yaml:L20939-L20948]` |

### Map follow-up and whole-repository search

Section 3 also covers annular geometry, pressure thrust, combined body/seal checks, thermal restraint, curvature stress and structural unit conversion. These are not counted as additional A8 families until map rows inside this package assign them; issue pending (2). `[src/digitalmodel/subsea/connectors/section_properties.py:L42-L69]` `[src/digitalmodel/subsea/connectors/connector_design.py:L174-L215]` `[src/digitalmodel/subsea/connectors/thermal_expansion.py:L80-L88]` `[src/digitalmodel/subsea/connectors/bending_analysis.py:L61-L73]` `[src/digitalmodel/subsea/connectors/orcaflex_export.py:L101-L110]`

A whole-repository Python search, including `scripts/`, also finds a separate annular section calculation in `calculate_section_properties`; it computes its own annular integrals and stiffness and is a map follow-up, not a counted-family A8 miss. `[src/digitalmodel/subsea/jumper_tools/jumper_section_properties.py:L54-L105]`

```text
rg -n 'end_cap_force|verify_connector|thermal_expansion_load|bending_from_radius|moment_of_inertia|alpha.*delta_temperature|youngs_modulus.*radius' --glob '*.py' .
```

## 10. Coverage and open items

### Read coverage

All eight package Python files and all three test files are covered: `__init__.py`, `section_properties.py`, `connector_design.py`, `thermal_expansion.py`, `bending_analysis.py`, `jumper_catalog.py`, `fatigue.py`, `orcaflex_export.py`; tests are `tests/subsea/connectors/test_connector_design.py`, `tests/subsea/connectors/test_fatigue_integration.py` and `tests/subsea/connectors/test_orcaflex_export.py` (main also has `tests/subsea/connectors/test_orcaflex_line_assembly.py`, not covered by the 78-case count). Their test functions and parameter rows, rather than the original inventory estimate, define the 78-case offline scope. `[src/digitalmodel/subsea/connectors/__init__.py:L17-L49]` `[tests/subsea/connectors/test_connector_design.py:L41-L195]` `[tests/subsea/connectors/test_fatigue_integration.py:L54-L214]` `[tests/subsea/connectors/test_orcaflex_export.py:L49-L206]`

Documentation discovery covered the module hook in `docs/skills/fatigue-assessment/SKILL.md`, the path/index entries in `docs/STRUCTURE.md` and `docs/structure.yaml`, both implementation-map surfaces and the adjacent `docs/domains/subsea/connectors/seals.md`; the adjacent illustrations are not calculation inputs. `[docs/skills/fatigue-assessment/SKILL.md:L49-L79]` `[docs/STRUCTURE.md:L1127-L1127]` `[docs/structure.yaml:L2249-L2250]` `[docs/domains/subsea/connectors/seals.md:L1-L11]`

The two archive inventories returned package-path matches; archive metadata is not used as method or qualification evidence. `[docs/archive/archive-blob-map-2026-10-08.csv:L1122-L1124]` `[docs/archive/archive-candidates-2026-10-08.csv:L1122-L1124]`

### Maintainer-tracked open items

| Item | Disposition / responsible function | Tracking |
| --- | --- | --- |
| U1 standards basis | Resolve applicable editions, clauses and code-reference titles; engineering calculations quality manager | issue pending (1) |
| U2 fatigue curve edition | Resolve 2011/2021 agreement and clause applicability before standards qualification; engineering calculations quality manager | #2007 |
| U3 sidecars and factors | Assess provenance emission and acceptance-factor qualification; calculation maintenance | issue pending (1), #3342 |
| Basic numerical domains, governing fibre, pressure approximation, manufacturer MBR | No physical design acceptance is inferred from existing tests; calculation maintenance | #3342 |
| Complete dynamic model and worked topology | Structural fragment and homogeneous fatigue checks remain bounded; integration maintenance | #2007 |
| Missing method-family coverage | Add/reconcile the section-3 families, including outside-package annular geometry; registry maintenance | issue pending (2) |
| Seal illustration link | Confirm intended start-state image and add a local link detection check; documentation maintenance | issue pending (3) |
| Public-function consistency checker and clearance | This delivery changes no checker or tests; documentation maintenance and engineering calculations quality manager retain consistency automation and independent clearance | #3335 |

No client-derived input is retained or used in the examples, whose fixtures explicitly declare synthetic assumptions; no private sidecar identifier is supplied by this pack. `[tests/subsea/connectors/test_fatigue_integration.py:L33-L40]` `[tests/subsea/connectors/test_orcaflex_export.py:L4-L7]`
