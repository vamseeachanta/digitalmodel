# Subsea trees module knowledge pack

| Header | Value |
|---|---|
| Module / repository | subsea/trees / digitalmodel |
| Package path | `src/digitalmodel/subsea/trees` |
| Pack revision / status | 0 / DRAFT |
| Code revision | `680b386ed62eacb40125a05fc0783f5f981082c3` |
| Analysis family | Engineering calculations (EC); AQG r0 Python calculations |
| Quality manager role | Engineering calculations quality manager |

## 1. Purpose and scope

The core provides rating-envelope containment, caller-sourced equipment records, liquid Cv/trim/choking calculations and separate-port velocity-capacity handoffs. [src/digitalmodel/subsea/trees/__init__.py:L4-L16]

The routing registry classifies the containing subsea domain as stable; it does not establish a separate tree-module qualification. [docs/registry/module-routing.yaml:L617-L623]

The package excludes full material qualification, combined bending/external-pressure assessment and gas/transient multiphase simulation. [src/digitalmodel/subsea/trees/__init__.py:L18-L20]

The package's broad network-deferral wording requires qualification: a downstream steady single-liquid composition already imports and calls `flow_handoff`, using supplied losses and a common datum rather than solving deliverability or connector mechanics. [src/digitalmodel/subsea/field/steady_handoff.py:L4-L10] [src/digitalmodel/subsea/field/steady_handoff.py:L203-L230]

## 2. Inputs and outputs

### Inputs

| API / quantities | Units / domain | Defaults and source |
|---|---|---|
| `tree_rating_check`: design pressure, rated pressure, temperature class, well temperature limits | psi; degrees Fahrenheit; design pressure nonnegative, rating/class from encoded sets, ordered well temperatures | All required; margin already applied by caller; finite-number validation is incomplete (section 6). [src/digitalmodel/subsea/trees/design_checks.py:L143-L194] |
| `select_rated_working_pressure`: design pressure | psi; nonnegative within encoded upper rating | Required; returns first containing encoded rating or raises. [src/digitalmodel/subsea/trees/design_checks.py:L121-L140] |
| `liquid_critical_drop`: inlet/vapour pressure, FL, FF | Absolute psi at the inlet condition; inlet positive and above vapour pressure; factors finite in (0,1] | All required; no fitted equipment/fluid defaults. [src/digitalmodel/subsea/trees/pressure_control.py:L52-L85] |
| `trim_cv`: full Cv, opening, characteristic, rangeability | Cv on U.S. gpm/psi basis; opening in [0,1]; full Cv positive; R>1 for equal-percentage | R defaults to None and is mandatory for equal-percentage; zero travel assumes tight shutoff. [src/digitalmodel/subsea/trees/pressure_control.py:L88-L100] |
| `valve_pressure_drop` / `series_pressure_drop`: rate, Cv(s), specific gravity | U.S. gpm; nonnegative rate/Cv; positive dimensionless specific gravity | All required; zero Cv permits only zero rate; an empty valve tuple yields zero summed loss. [src/digitalmodel/subsea/trees/pressure_control.py:L103-L119] |
| `liquid_choke_flow`: upstream/downstream pressures, Cv, specific gravity, critical differential | Absolute psi; nonnegative pressures/Cv, positive gravity/differential; downstream <= upstream | All required; reverse flow excluded. [src/digitalmodel/subsea/trees/pressure_control.py:L131-L145] |
| `bore_capacity`: diameter, density, coefficient | m, kg/m³, m/s·sqrt(kg/m³); all finite and positive | All required; no oilfield-to-SI coefficient conversion. [src/digitalmodel/subsea/trees/flow_capacity.py:L6-L13] [src/digitalmodel/subsea/trees/flow_capacity.py:L45-L52] |
| `flow_handoff`: two rates, two capacities, pressure and loss | m³/s, Pa; finite/nonnegative rates and pressures; loss <= upstream | All positional arguments required; None annulus capacity permits zero annulus rate only. [src/digitalmodel/subsea/trees/flow_capacity.py:L65-L79] |
| `TreeEntry`: key, topology, orientation, two bore sizes, pressure, temperatures, envelope, masses, valve count, source | m, Pa, °C, kg, count; positive dry mass/bore/envelope/rating; finite apparent wet mass; ordered temperatures | All required; single-bore requires None annulus; dual-bore requires positive annulus; positive integer valve count; HTTPS locator syntax checked, source contents not qualified. [src/digitalmodel/subsea/trees/tree_catalog.py:L14-L15] [src/digitalmodel/subsea/trees/tree_catalog.py:L30-L71] |
| `TreeCatalog`: entries; `get`: key; `select`: orientation, minimum bore, minimum pressure | Immutable entry tuple; bore m and pressure Pa positive; horizontal/vertical orientation | Entries default to (); no built-in public equipment records; duplicate keys rejected. [src/digitalmodel/subsea/trees/tree_catalog.py:L74-L101] |

### Outputs

| Return | Quantities / units / interpretation |
|---|---|
| `TreeRatingResult` | RWP psi; class bounds °F; pressure/temperature booleans; margin psi; utilisation dimensionless; combined passed flag. [src/digitalmodel/subsea/trees/design_checks.py:L86-L118] |
| Scalar hydraulic results / `ChokeFlow` | Cv, valve/series differential psi, critical differential psi; choke rate U.S. gpm, effective differential psi, critical/subcritical regime. [src/digitalmodel/subsea/trees/pressure_control.py:L83-L100] [src/digitalmodel/subsea/trees/pressure_control.py:L103-L145] |
| `BoreCapacity` / `FlowHandoff` | Positive ceiling m/s and m³/s; actual separate rates m³/s, downstream Pa, capacity boolean; rates are retained rather than clipped. [src/digitalmodel/subsea/trees/flow_capacity.py:L31-L42] [src/digitalmodel/subsea/trees/flow_capacity.py:L55-L79] |
| `TreeEntry` / selected entries | Frozen records and matching tuple; missing get key raises KeyError, no match selects (). [src/digitalmodel/subsea/trees/tree_catalog.py:L30-L45] [src/digitalmodel/subsea/trees/tree_catalog.py:L74-L101] |

No spatial origin, axes or phase convention is consumed by these scalar calculations; the catalog stores an envelope tuple without named coordinate axes or an origin, and no file reader/writer appears in the public exports. [src/digitalmodel/subsea/trees/tree_catalog.py:L30-L45] [src/digitalmodel/subsea/trees/__init__.py:L23-L49]

### Public definition inventory

| Public symbol | Interface | Evidence |
|---|---|---|
| `TreeRatingResult` | Inputs/outputs above | [src/digitalmodel/subsea/trees/design_checks.py:L87-L118] |
| `select_rated_working_pressure` | Inputs/outputs above | [src/digitalmodel/subsea/trees/design_checks.py:L121-L140] |
| `tree_rating_check` | Inputs/outputs above | [src/digitalmodel/subsea/trees/design_checks.py:L143-L216] |
| `BoreCapacity` | Inputs/outputs above | [src/digitalmodel/subsea/trees/flow_capacity.py:L32-L42] |
| `bore_capacity` | Inputs/outputs above | [src/digitalmodel/subsea/trees/flow_capacity.py:L45-L52] |
| `FlowHandoff` | Inputs/outputs above | [src/digitalmodel/subsea/trees/flow_capacity.py:L56-L62] |
| `flow_handoff` | Inputs/outputs above | [src/digitalmodel/subsea/trees/flow_capacity.py:L65-L79] |
| `liquid_critical_drop` | Inputs/outputs above | [src/digitalmodel/subsea/trees/pressure_control.py:L52-L85] |
| `trim_cv` | Inputs/outputs above | [src/digitalmodel/subsea/trees/pressure_control.py:L88-L100] |
| `valve_pressure_drop` | Inputs/outputs above | [src/digitalmodel/subsea/trees/pressure_control.py:L103-L111] |
| `series_pressure_drop` | Inputs/outputs above | [src/digitalmodel/subsea/trees/pressure_control.py:L114-L119] |
| `ChokeFlow` | Inputs/outputs above | [src/digitalmodel/subsea/trees/pressure_control.py:L123-L128] |
| `liquid_choke_flow` | Inputs/outputs above | [src/digitalmodel/subsea/trees/pressure_control.py:L131-L145] |
| `TreeEntry` | Inputs/outputs above | [src/digitalmodel/subsea/trees/tree_catalog.py:L31-L71] |
| `TreeCatalog` | Inputs/outputs above | [src/digitalmodel/subsea/trees/tree_catalog.py:L75-L101] |
| `TreeCatalog.get` | Inputs/outputs above | [src/digitalmodel/subsea/trees/tree_catalog.py:L86-L91] |
| `TreeCatalog.select` | Inputs/outputs above | [src/digitalmodel/subsea/trees/tree_catalog.py:L93-L101] |

## 3. Method and governing standards

| Method / implementation | Basis and qualification |
|---|---|
| `select_rated_working_pressure`; `tree_rating_check` | Select first encoded RWP >= design pressure; contain well temperatures; margin=RWP−design pressure; utilisation=design pressure/RWP; pass is the conjunction. API 6A / API 17D are named, but precise edition and clause metadata are unavailable; clause text not checked against the licensed copy. No standard table values are reproduced here. [src/digitalmodel/subsea/trees/design_checks.py:L121-L140] [src/digitalmodel/subsea/trees/design_checks.py:L178-L215] |
| `bore_capacity` | Caller-qualified C gives velocity C/sqrt(density) and circular-area rate pi·diameter²·velocity/4; API RP 14E is the intended screen, excluding sand erosion, corrosion, slip and pressure-loss prediction. [src/digitalmodel/subsea/trees/flow_capacity.py:L6-L17] [src/digitalmodel/subsea/trees/flow_capacity.py:L45-L52] |
| `trim_cv` | Linear Cv=full Cv·opening; equal-percentage Cv=full Cv·R^(opening−1), with a separately assumed zero-travel shutoff. The code cites Emerson, Control Valve Handbook, sixth edition (2023), sections 1.4 and 5.8.3; ideal-trim and leakage/installed-flow limits remain explicit. [src/digitalmodel/subsea/trees/pressure_control.py:L6-L23] [src/digitalmodel/subsea/trees/pressure_control.py:L88-L100] |
| `valve_pressure_drop`; `series_pressure_drop` | Specific gravity·(Q/Cv)² in psi at U.S. gpm, summed for a common-rate series path; zero flow/closed valve is a special case. [src/digitalmodel/subsea/trees/pressure_control.py:L103-L119] |
| `liquid_critical_drop`; `liquid_choke_flow` | FL²(P1−FF·Pv), then min(actual drop,critical drop) and Cv·sqrt(effective drop/SG); pressure factors supplied by caller, no attached fittings or reverse-flow solution. [src/digitalmodel/subsea/trees/pressure_control.py:L52-L85] [src/digitalmodel/subsea/trees/pressure_control.py:L131-L145] |
| `flow_handoff`; `TreeCatalog.select` | Subtract supplied pressure loss and flag separate-port rate excess; filter records by orientation, bore and pressure, without independently qualifying their source or temperature applicability. [src/digitalmodel/subsea/trees/flow_capacity.py:L65-L79] [src/digitalmodel/subsea/trees/tree_catalog.py:L93-L101] |

Public method references opened for this pack: [Emerson/Fisher, Control Valve Sourcebook — Oil & Gas, 2013, chapter 3, pp. 3-3 and 3-5, Determining Allowable Sizing Pressure Drop](https://www.emerson.com/is/content/emerson/en/final-control/pressure-management/jt-valves/documents/guide-control-valve-sourcebook-oil-gas-fisher-en-135836.pdf); [Emerson, Control Valve Handbook, sixth edition, August 2023, sections 1.4 and 5.8.3](https://www.emerson.com/documents/automation/control-valve-handbook-en-3661206.pdf).

UNVERIFIED: API 6A and API 17D editions, exact clause/table locators and qualification of the encoded rating basis remain unestablished; clause text not checked against the licensed copy; follow-up #2003. [src/digitalmodel/subsea/trees/design_checks.py:L15-L24] [src/digitalmodel/subsea/trees/pressure_control.py:L20-L23]

UNVERIFIED: API RP 14E edition/clause and coefficient selection remain unestablished; clause text not checked against the licensed copy; follow-up #2003. [src/digitalmodel/subsea/trees/flow_capacity.py:L6-L13]

No `Citation` sidecar is returned by the rating, choking or capacity calculations; outputs carry numerical fields rather than standards provenance, so a method reference here does not establish fail-closed calculation provenance; follow-up #2003. [src/digitalmodel/subsea/trees/design_checks.py:L206-L216] [src/digitalmodel/subsea/trees/pressure_control.py:L83-L85] [src/digitalmodel/subsea/trees/pressure_control.py:L143-L145] [src/digitalmodel/subsea/trees/flow_capacity.py:L31-L52]

## 4. Validated and regression examples

The validated cases below use synthetic inputs and independent closed-form arithmetic, not measured equipment or standard-table benchmarks; expected-value derivations are present in the existing tests. [src/digitalmodel/subsea/trees/flow_capacity.py:L9-L13] [tests/subsea/trees/test_flow_capacity.py:L16-L21] [tests/subsea/trees/test_pressure_control.py:L111-L135]

| ID / class | Source, input fixture and expected result | Tolerance / test node / offline result at code revision |
|---|---|---|
| V1 / validated arithmetic | Inline fixture diameter=1 m, density=100 kg/m³, C=20 m/s·sqrt(kg/m³); C/sqrt(density)=2 m/s and circular-area flow=pi/2 m³/s; closed-form geometry with supplied C, not validation of erosion physics. [tests/subsea/trees/test_flow_capacity.py:L16-L21] | Velocity exact; rate uses test `pytest.approx`; C-G2 additionally checks <=1e-12 m³/s absolute error. `tests/subsea/trees/test_flow_capacity.py::test_capacity_uses_explicit_si_coefficient` — PASS. [tests/subsea/trees/test_flow_capacity.py:L16-L21] |
| V2 / validated arithmetic | Inline P1=100 psia, Pv=10 psia, FL=0.8, FF=0.9; FL²(P1−FF·Pv)=58.24 psi; Fisher, Control Valve Sourcebook — Oil & Gas (2013), chapter 3, p. 3-5, no-fittings case. [tests/subsea/trees/test_pressure_control.py:L111-L121] | Test `pytest.approx`; C-G2 checks <=1e-12 psi absolute error. `tests/subsea/trees/test_pressure_control.py::test_critical_drop_from_supplied_fluid_and_recovery_factors` — PASS. [tests/subsea/trees/test_pressure_control.py:L116-L121] |
| V3 / validated arithmetic | Same inlet/factors; Cv=10, SG=0.91, P2=20 or 30 psia; both drops exceed 58.24 psi and 10·sqrt(58.24/0.91)=80 U.S. gpm; Fisher (2013), chapter 3, pp. 3-3 and 3-5. [tests/subsea/trees/test_pressure_control.py:L124-L135] | Test `pytest.approx`; C-G2 checks <=1e-12 U.S. gpm absolute error. `tests/subsea/trees/test_pressure_control.py::test_derived_critical_drop_caps_flow_at_both_outlet_pressures[20]` and `tests/subsea/trees/test_pressure_control.py::test_derived_critical_drop_caps_flow_at_both_outlet_pressures[30]` — both PASS. [tests/subsea/trees/test_pressure_control.py:L124-L135] |
| R1 / regression | Inline capacities from V1; rates 1 and 0.1 m³/s, pressure 1000 Pa, drop 200 Pa; retained rates and 800 Pa downstream, capacity flag true; excess port rates flagged false. [tests/subsea/trees/test_flow_capacity.py:L24-L33] | Exact values/booleans; `tests/subsea/trees/test_flow_capacity.py::test_handoff_preserves_separate_ports_and_pressure` — PASS. [tests/subsea/trees/test_flow_capacity.py:L24-L33] |
| R2 / regression | Inline synthetic equipment fixture; matching orientation/bore/pressure returns the original entry; each excluded query returns (); duplicate key raises ValueError; no equipment validation claim. [tests/subsea/trees/test_tree_catalog.py:L23-L45] | Zero mismatched entries (count); `tests/subsea/trees/test_tree_catalog.py::test_registry_selects_by_configuration_bore_and_pressure` — PASS. [tests/subsea/trees/test_tree_catalog.py:L36-L45] |

Offline execution record: BASE module/routing command — 107 run, 107 passed, 0 failed, 0 skipped, 0 NOT_RUN; supplemental contracts/downstream command — 764 run, 764 passed, 0 failed, 0 skipped, 0 NOT_RUN; pin `680b386ed62eacb40125a05fc0783f5f981082c3`; the same two commands on the final uncommitted tree returned 107/107 and 764/764 passes, respectively, with 0 failed, skipped or NOT_RUN cases; results are direct observations retained in the check record, not historical documentation counts.

## 5. QA gates

Gate applicability follows AQG r0, section 10, Python calculations; G5 applies to every family (AQG r0, sections 9–11).

| Gate | Disposition | Executable module-specific checks and numeric criterion |
|---|---|---|
| G0 | Applicable | C-G0A: existing negative/reversed-input tests raise exactly 1 ValueError per invalid call (count); rating negative-pressure and inverted-temperature nodes plus capacity/choke/catalog invalid-input cases. [tests/subsea/trees/test_design_checks.py:L151-L168] [tests/subsea/trees/test_flow_capacity.py:L45-L48] [tests/subsea/trees/test_pressure_control.py:L173-L203] [tests/subsea/trees/test_tree_catalog.py:L48-L57] |
| G0 | Applicable | C-G0B: unit-route check `tests/subsea/trees/test_flow_capacity.py::test_handoff_preserves_separate_ports_and_pressure`: downstream=800 Pa with 0 Pa error, separate rates unchanged with 0 m³/s error; `tests/subsea/trees/test_pressure_control.py::test_liquid_valve_losses_add_in_series`: single loss=4 psi, series=5 psi with 0 psi error. Caller qualification of C/Cv/fluid properties remains separate. [tests/subsea/trees/test_flow_capacity.py:L24-L33] [tests/subsea/trees/test_pressure_control.py:L24-L30] #2003. |
| G0 | Applicable, qualification open | C-G0C: inspect the methods in section 3; criterion=0 missing edition/clause/sidecar records (count). The encoded rating/C basis does not meet that criterion; tracked by #2003. [src/digitalmodel/subsea/trees/pressure_control.py:L20-L23] [src/digitalmodel/subsea/trees/flow_capacity.py:L6-L13] [src/digitalmodel/subsea/trees/design_checks.py:L206-L216] |
| G1 | Applicable | C-G1: import through `tests/subsea/trees/test_tree_catalog.py::test_package_exports_delivered_tree_surface` and run all four tree test files; criterion=0 missing exports, 0 failed tests, 0 skipped tree tests (counts). No solver load route or program writer is implemented by the package exports. [tests/subsea/trees/test_tree_catalog.py:L60-L66] [src/digitalmodel/subsea/trees/__init__.py:L23-L49] |
| G2 | Applicable, arithmetic only | C-G2: execute V1–V3 and the independent literal check below; criterion <=1e-12 m/s, m³/s, psi or U.S. gpm absolute error respectively; this is arithmetic precision, not an equipment/design tolerance. [tests/subsea/trees/test_flow_capacity.py:L16-L21] [tests/subsea/trees/test_pressure_control.py:L116-L135] |
| G3 | NOT_APPLICABLE | No transient dynamics implementation; time-step/simulation-duration gate does not apply to these deterministic screens. [src/digitalmodel/subsea/trees/__init__.py:L18-L20] |
| G4 | NOT_APPLICABLE | No diffraction mesh, hydrostatic model or solver interface in the exported tree surface. [src/digitalmodel/subsea/trees/__init__.py:L23-L49] |
| G5 | Applicable, clearance pending | C-G5: resolve every citation at the code pin, collect every section-4 node, reconcile before/after test outcomes and pack lint; criterion=0 unresolved citations, 0 missing nodes, 0 changed test outcomes, 0 lint findings (counts). Independent quality-manager signature remains required (AQG r0, sections 9–11). |

C-G2 is executable with the package on PYTHONPATH; its literal inputs and hand-derived results are the existing fixtures above. [tests/subsea/trees/test_flow_capacity.py:L16-L21] [tests/subsea/trees/test_pressure_control.py:L116-L135]

```python
import math
from digitalmodel.subsea.trees import bore_capacity, liquid_critical_drop, liquid_choke_flow
capacity = bore_capacity(1, 100, 20)
assert abs(capacity.velocity_m_s - 2) <= 1e-12
assert abs(capacity.rate_m3_s - math.pi / 2) <= 1e-12
critical = liquid_critical_drop(100, 10, 0.8, 0.9)
assert abs(critical - 58.24) <= 1e-12
for outlet in (20, 30):
    assert abs(liquid_choke_flow(100, outlet, 10, 0.91, critical).flow_gpm - 80) <= 1e-12
```

G0C is an open qualification check; a passing software suite does not close it, and G5 clearance is not claimed by this DRAFT pack. [src/digitalmodel/subsea/trees/__init__.py:L13-L16]

## 6. Known failure modes and pitfalls

sweep: 17 found

The sweep entries below include intentional boundary policies and unit assumptions, as well as unguarded numerical paths; repeated lexical matches are grouped by behavior and implementing definition. [src/digitalmodel/subsea/trees/pressure_control.py:L88-L145] [src/digitalmodel/subsea/trees/flow_capacity.py:L65-L79] [src/digitalmodel/subsea/trees/tree_catalog.py:L74-L101]

Exact discovery commands (case-sensitive package search; every source file is subsequently read):

```sh
rg -n 'except|continue|return None|return \[\]|return \{\}|= 0(\.0)?\b|1970|0\.05|int\(|float\(|cache|units|psi|gpm|kg|metre|Celsius|Fahrenheit' src/digitalmodel/subsea/trees --glob '*.py'
rg -n 'except|continue|return|default|0\.0|1970|0\.05|int\(|float\(|cache' src/digitalmodel/subsea/trees --glob '*.py'
```

| Item | Symptom / cause at code pin | Detection / follow-up |
|---|---|---|
| S1 | Rating input checks reject negative pressure/reversed temperatures but do not enforce finite values; result fields can be nonfinite rather than raising. [src/digitalmodel/subsea/trees/design_checks.py:L132-L139] [src/digitalmodel/subsea/trees/design_checks.py:L178-L204] | no detection check exists for nonfinite rating input; issue pending (1). |
| S2 | Utilisation fallback emits infinity if RWP is false; normal public entry first rejects an RWP outside the encoded positive set, making that branch unreachable for validated input. [src/digitalmodel/subsea/trees/design_checks.py:L180-L184] [src/digitalmodel/subsea/trees/design_checks.py:L203-L204] | C-G0A invalid-rating test; no fallback behavior validation is claimed. [tests/subsea/trees/test_design_checks.py:L151-L153] #2003. |
| S3 | Equal-percentage zero travel forces Cv=0 instead of the exponential limit; assumed tight shutoff can be mistaken for leakage prediction. [src/digitalmodel/subsea/trees/pressure_control.py:L14-L18] [src/digitalmodel/subsea/trees/pressure_control.py:L95-L100] | C-G1 trim test, zero Cv in the declared coefficient units; applicability #2003. [tests/subsea/trees/test_pressure_control.py:L17-L21] |
| S4 | Zero flow through zero Cv returns 0 psi; a nonzero rate through zero Cv raises. [src/digitalmodel/subsea/trees/pressure_control.py:L103-L111] | C-G0B loss test, 0 psi for closed/no-flow; exactly 1 ValueError for closed/nonzero flow. [tests/subsea/trees/test_pressure_control.py:L24-L30] #2003. |
| S5 | Empty series tuple returns zero summed loss even at positive flow; no path-completeness criterion is enforced. [src/digitalmodel/subsea/trees/pressure_control.py:L114-L119] | no detection check exists for empty series input; issue pending (1). |
| S6 | Actual differential is capped at supplied critical differential; regime equality is critical and reverse gradient raises. This is a prescribed screen rather than an independent network solution. [src/digitalmodel/subsea/trees/pressure_control.py:L131-L145] | C-G2 V3; onset check tests equality and 50 U.S. gpm with 0 U.S. gpm error. [tests/subsea/trees/test_pressure_control.py:L151-L161] #2003. |
| S7 | Missing annulus capacity gives a 0 m³/s annulus ceiling, after rejecting a nonzero annulus rate; ports are never combined. [src/digitalmodel/subsea/trees/flow_capacity.py:L65-L79] | C-G1 single-bore test, zero annulus permitted and exactly 1 ValueError on nonzero annulus. [tests/subsea/trees/test_flow_capacity.py:L36-L42] #2003. |
| S8 | Default catalog entries=() contains no equipment; missing-key get raises rather than providing a default tree. [src/digitalmodel/subsea/trees/tree_catalog.py:L74-L91] | C-G1 empty-registry test, 0 entries and exactly 1 KeyError; public data gap #2003. [tests/subsea/trees/test_tree_catalog.py:L16-L20] |
| S9 | Filter returns () for no matching equipment; temperature, mass and valve criteria are not query arguments. [src/digitalmodel/subsea/trees/tree_catalog.py:L93-L101] | C-G1 R2, 0 returned entries for each excluded query; source qualification #2003. [tests/subsea/trees/test_tree_catalog.py:L36-L45] |
| S10 | Rating units are psi and °F; no SI catalog-to-rating conversion is implemented in the rating signature. [src/digitalmodel/subsea/trees/design_checks.py:L150-L165] | no detection check exists for cross-API unit misuse; #2003. |
| S11 | Valve/choke quantities use U.S. gpm/psi and absolute choke pressures; a consistent-looking SI call can silently apply the wrong unit basis. [src/digitalmodel/subsea/trees/pressure_control.py:L12-L23] [src/digitalmodel/subsea/trees/pressure_control.py:L58-L68] [src/digitalmodel/subsea/trees/pressure_control.py:L131-L137] | C-G0B checks the declared arithmetic basis only; no detection check exists for pressure-datum/unit misuse; #2003. |
| S12 | Capacity C is explicitly SI and supplied; passing an unchanged oilfield-unit C changes the velocity/rate result without a unit-conversion error. [src/digitalmodel/subsea/trees/flow_capacity.py:L6-L13] | C-G2 V1 checks declared SI arithmetic; no detection check exists for coefficient provenance/unit misuse; #2003. |
| S13 | Catalog dimensions/mass/pressure/temperature use m/kg/Pa/°C; wet mass is apparent and only required finite. Source URL syntax is not source qualification. [src/digitalmodel/subsea/trees/tree_catalog.py:L14-L15] [src/digitalmodel/subsea/trees/tree_catalog.py:L59-L71] | C-G0A invalid-record cases; no detection check exists for unit/source-content qualification; #2003. |
| S14 | Positive full Cv and finite R can still produce a zero equal-percentage coefficient by arithmetic underflow; linear multiplication also has no post-result validation. [src/digitalmodel/subsea/trees/pressure_control.py:L88-L100] | no detection check exists for representability of trim output; issue pending (1). |
| S15 | Valve division/squaring and accumulated series loss have no post-result finite check; finite large inputs can raise OverflowError or produce nonfinite loss. [src/digitalmodel/subsea/trees/pressure_control.py:L103-L119] | no detection check exists for extreme valve/series outputs; issue pending (1). |
| S16 | Choke rate multiplication can overflow to infinity for finite inputs despite finite-input validation. [src/digitalmodel/subsea/trees/pressure_control.py:L138-L145] | no detection check exists for nonfinite final choke rate; issue pending (1). |
| S17 | Capacity area arithmetic can underflow to zero or overflow before return; `BoreCapacity` rejects zero/nonfinite constructed ceilings, but extreme arithmetic is not covered by existing input tests. [src/digitalmodel/subsea/trees/flow_capacity.py:L38-L52] | C-G0A covers ordinary invalid input only; no detection check exists for extreme capacity arithmetic; issue pending (1). |

The complete source contains no exception-swallowing handler, record-skipping continue, explicit return None, error-path empty-list/dict return, external-text int/float conversion, epoch default, percentage default or empty-result cache writer; the infinity conversion in S2 and empty tuple policies in S8–S9 are the relevant matches. [src/digitalmodel/subsea/trees/design_checks.py:L121-L216] [src/digitalmodel/subsea/trees/pressure_control.py:L41-L145] [src/digitalmodel/subsea/trees/flow_capacity.py:L26-L79] [src/digitalmodel/subsea/trees/tree_catalog.py:L25-L101]

| Issue lead / source mismatch | Finding and detection |
|---|---|
| #484 / #2003 | The historical absence of catalog/flow modules is superseded by delivered exports and tests; clause-level and equipment-data qualification remains open. C-G1 checks exports and runs the module suite. [src/digitalmodel/subsea/trees/__init__.py:L4-L20] [tests/subsea/trees/test_tree_catalog.py:L60-L66] |
| #2006 | The package deferral is broader than current field composition; C-G1 supplemental downstream suite checks the existing delegate, but connector geometry and a general network remain outside the supplied-loss model. [src/digitalmodel/subsea/trees/__init__.py:L18-L20] [src/digitalmodel/subsea/field/steady_handoff.py:L4-L10] [src/digitalmodel/subsea/field/steady_handoff.py:L203-L230] |
| Historical plan and mapping | A proposed fixture/adapter and an older no-coverage statement are not evidence of delivered capability; no detection check exists for documentation drift. Follow-up #2003. [docs/plans/2026-05-05-issue-484-subsea-tree-modeling.md:L16-L32] [docs/field-development/subsea-production-systems-mapping.md:L96-L103] |

## 7. Lessons log

| Date | Entry | Lesson / evidence | Pack change / shared record |
|---|---|---|---|
| 2026-12-08 | Initial code-pin review | Supplied coefficients, a scalar capacity flag and a handoff record do not qualify equipment or solve a network. [src/digitalmodel/subsea/trees/__init__.py:L13-L20] [src/digitalmodel/subsea/trees/flow_capacity.py:L6-L17] | Scope, units and qualification limits recorded in sections 1–6; shared record not assigned; #3335. |
| 2026-12-08 | Numerical-domain inspection | Finite inputs do not guarantee a finite final choking rate or a representable trim coefficient. [src/digitalmodel/subsea/trees/pressure_control.py:L88-L100] [src/digitalmodel/subsea/trees/pressure_control.py:L138-L145] | S14–S16 and issue pending (1); no calculation change. |

## 8. Ownership

Proposed review roles: engineering calculations quality manager, engineering calculations deputy quality manager and module maintainers; producing discipline: engineering calculations. Independent clearance and deputy appointment are not recorded by this DRAFT; #3335 (AQG r0, section 11).

Escalation of input basis, ambiguous clauses or altered tolerances will go to the engineering calculations quality manager; cross-family or scope questions will go to the maintainers (AQG r0, section 11).

## 9. Dependencies and implementation inventory

Runtime upstream dependencies are Python math, dataclasses and URL parsing plus the package's local definitions; no source-file reader, solver interface or external equipment dataset is imported. [src/digitalmodel/subsea/trees/design_checks.py:L57-L59] [src/digitalmodel/subsea/trees/pressure_control.py:L35-L38] [src/digitalmodel/subsea/trees/flow_capacity.py:L20-L23] [src/digitalmodel/subsea/trees/tree_catalog.py:L18-L22] [src/digitalmodel/subsea/trees/__init__.py:L23-L42]

The observed downstream field handoff delegates to the tree capacity/handoff objects and function; it does not provide another tree hydraulic implementation. [src/digitalmodel/subsea/field/steady_handoff.py:L27-L31] [src/digitalmodel/subsea/field/steady_handoff.py:L203-L230]

### Map basis and counted families

UNVERIFIED: equivalence to the requested historical implementation-map branch cannot be established because that ref is absent locally and from advertised remote heads; A8 remains unestablished, issue pending (2).

Supplemental map inspection uses `docs/registry/implementation-map.yaml` at the code pin, blob `2147076aad38fe033dafc942c422460c587beebb`, with declared data revision `270c8759c374b67a7f032953e7fcdb14e0224461`; the declared field is metadata rather than verification of historical-branch identity. [docs/registry/implementation-map.yaml:L1-L3]

At this supplemental snapshot all 19 family records were enumerated; none has an implementation row with a path inside the package, giving 0 module map families, 0 inventory entries and 0 counted families; the ranking/tie-break and counted-family Python-re search are therefore NOT_APPLICABLE for this snapshot only. [docs/registry/implementation-map.yaml:L361-L54598]

This empty supplemental inventory does not establish the required historical-map acceptance; it is not a passing substitute for the unavailable snapshot. Follow-up: issue pending (2).

Map follow-up, issue pending (2): add rating containment/selection, source-bearing equipment filtering, ideal trim, liquid Cv and series loss, no-fittings critical differential/choke capping, velocity/area capacity and separate-port handoff; those are the section-3 families with executable definitions. [src/digitalmodel/subsea/trees/design_checks.py:L121-L216] [src/digitalmodel/subsea/trees/tree_catalog.py:L74-L101] [src/digitalmodel/subsea/trees/pressure_control.py:L52-L145] [src/digitalmodel/subsea/trees/flow_capacity.py:L45-L79]

### Whole-repository discovery

The supplemental discovery includes `scripts/` and searches tracked Python definitions and callers; this search is separate from the counted-family signal procedure.

```sh
rg -n 'subsea[./]trees|tree_rating_check|select_rated_working_pressure|liquid_critical_drop|bore_capacity|TreeCatalog' src scripts tests docs --glob '*.py' --glob '*.md' --glob '*.html'
rg -n 'def (liquid_critical_drop|liquid_choke_flow|valve_pressure_drop|series_pressure_drop|trim_cv|bore_capacity|flow_handoff|tree_rating_check|select_rated_working_pressure)' --glob '*.py' .
```

`flow_handoff` in field composition is delegation; related HIPPS liquid sizing independently evaluates a fitted-valve choking limit, so it is an outside-package method-map follow-up rather than a tree-package counted miss. [src/digitalmodel/subsea/field/steady_handoff.py:L219-L230] [src/digitalmodel/subsea/hipps/valve_sizing.py:L69-L158]

## 10. Coverage and open items

The source inventory comprises `__init__.py`, `design_checks.py`, `pressure_control.py`, `flow_capacity.py` and `tree_catalog.py`; the public definition table in section 2 covers their classes/functions and catalog query methods. [src/digitalmodel/subsea/trees/__init__.py:L23-L49] [src/digitalmodel/subsea/trees/tree_catalog.py:L86-L101]

The four existing tree test modules and their empty initializer were read; each collected tree case was executed, along with the routing contract, contract domain and downstream field suite. [tests/subsea/trees/test_design_checks.py:L1-L185] [tests/subsea/trees/test_pressure_control.py:L1-L221] [tests/subsea/trees/test_flow_capacity.py:L1-L48] [tests/subsea/trees/test_tree_catalog.py:L1-L66] [tests/subsea/field/test_steady_handoff.py:L11-L16]

| Documentation discovered and read | Treatment / follow-up |
|---|---|
| `docs/plans/2026-05-05-issue-484-subsea-tree-modeling.md` | Historical proposal, not evidence of installed fixture, adapter, gas flow or qualification; #2003. [docs/plans/2026-05-05-issue-484-subsea-tree-modeling.md:L16-L32] |
| `docs/field-development/subsea-production-systems-mapping.md` | Older no-tree-coverage row is superseded by current source; #2003. [docs/field-development/subsea-production-systems-mapping.md:L96-L103] [src/digitalmodel/subsea/trees/__init__.py:L4-L16] |
| `docs/domains/subsea/trees/issue-2003-slice1.html` | Historical liquid differential derivation and test/review record; its historical counts are not current execution counts; #2003. [docs/domains/subsea/trees/issue-2003-slice1.html:L15-L51] |
| `docs/domains/subsea/debris_cap.md` | Descriptive equipment note, not an implemented cap calculation or numerical QA reference; #2003. [docs/domains/subsea/debris_cap.md:L1-L10] |
| `docs/STRUCTURE.md` | Discovery index names the tree tests; execution counts are re-derived; #3335. [docs/STRUCTURE.md:L1144-L1144] |
| `docs/research/field-development-source-evidence-1794.md` | Identifying application material excluded from the public pack; no values or identifying entries reused; public-source qualification remains with #2003. [docs/research/field-development-source-evidence-1794.md:L100-L133] |

Supplemental dependency/caller reading covers `subsea/field/steady_handoff.py`, its tests, and the HIPPS liquid sizing method; inventory and citations remain bounded to the tree package. [src/digitalmodel/subsea/field/steady_handoff.py:L27-L31] [tests/subsea/field/test_steady_handoff.py:L55-L68] [src/digitalmodel/subsea/hipps/valve_sizing.py:L69-L158]

| Open item | Responsibility | Tracking / closure criterion |
|---|---|---|
| API 6A/API 17D edition, clause and rating provenance; section-3 first UNVERIFIED claim; sidecar gap | Maintainers / engineering calculations quality manager | #2003; establish qualified references and machine-readable calculation provenance without copying licensed tables. [src/digitalmodel/subsea/trees/design_checks.py:L15-L24] [src/digitalmodel/subsea/trees/design_checks.py:L206-L216] |
| API RP 14E edition/clause and qualified SI coefficient; section-3 second UNVERIFIED claim | Maintainers / engineering calculations quality manager | #2003; document unit conversion, fluid/applicability and coefficient evidence. [src/digitalmodel/subsea/trees/flow_capacity.py:L6-L13] |
| Numerical-domain and empty-series behavior; S1, S5, S14–S17 | Maintainers | issue pending (1); add explicit domain/output criteria and independent boundary tests. [src/digitalmodel/subsea/trees/design_checks.py:L178-L204] [src/digitalmodel/subsea/trees/pressure_control.py:L88-L145] [src/digitalmodel/subsea/trees/flow_capacity.py:L38-L52] |
| Equipment/source qualification, caller unit/reference basis and intentional default policies; S3–S13 | Maintainers / engineering calculations quality manager | #2003; qualify equipment inputs and unit/datum basis; no equipment-backed validation is claimed. [src/digitalmodel/subsea/trees/tree_catalog.py:L4-L15] [src/digitalmodel/subsea/trees/pressure_control.py:L12-L32] |
| Historical map provenance and missing section-3 method families; section-9 UNVERIFIED claim | Maintainers / engineering calculations quality manager | issue pending (2); provide immutable map bytes, add method rows, rerun the specified family procedure. [docs/registry/implementation-map.yaml:L1-L3] |
| Historical documentation and broad network-deferral wording | Maintainers | #2003 / #2006; distinguish existing prescribed-loss field wiring from unimplemented mechanical/general network scope. [src/digitalmodel/subsea/trees/__init__.py:L18-L20] [src/digitalmodel/subsea/field/steady_handoff.py:L4-L10] |
| Independent pack clearance, deputy appointment and shared-log record | Engineering calculations quality manager / maintainers | #3335; resolve issue drafts, verify the independent sample and record clearance (AQG r0, section 11). |
| Equipment-backed worked case and coupled mechanics/dynamics | Maintainers | #2003 / #2006 / #3342; independent physical/standards evidence beyond the synthetic arithmetic in section 4. [src/digitalmodel/subsea/trees/__init__.py:L13-L20] |

The calculation-citation contract was readable; no licensed copy or private repository was read, no private values are included, and no private sidecar entry is asserted; standards and equipment qualification remain open rather than silently satisfied. [src/digitalmodel/subsea/trees/__init__.py:L13-L20]

Draft references are issue proposals; issue-number acceptance remains pending until the maintainers open them and replace the markers. Independent review and clearance have not occurred (AQG r0, section 11).
