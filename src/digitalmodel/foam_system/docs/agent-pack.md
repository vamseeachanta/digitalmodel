# Foam-system module knowledge pack

| Header | Value |
| --- | --- |
| Package | `src/digitalmodel/foam_system` |
| Code pin | `500e789be6c7e7b3e87af312947fa8967c471b71` |
| Status | DRAFT; software contracts documented, engineering qualification incomplete |
| Import | `digitalmodel.foam_system` |

Summary: this pack records the implemented screening interfaces and their
limits. Source locators establish software behavior; they do not establish
engineering acceptance. Synthetic examples check arithmetic only. Governing
criteria and applicability remain NOT_EVALUATED.

### Revision history

| Revision | Date | What changed and why |
| --- | --- | --- |
| 0 | 2026-11-05 | Record the public inventory, synthetic example and qualification gaps so documentation drift is detectable. |
| 1 | 2026-12-23 | Add the fire-water pump redundancy screen (#3821 job 6) to the inventory. |

## 1. Purpose and scope

The package calculates protected-area solution demand, concentrate quantity,
proportioner envelope checks and hydraulic demand for a tree network. The
workflow combines these calculations and writes CSV outputs. Criteria may be
inline or selected from the shipped YAML library. This is screening only.
[src/digitalmodel/foam_system/sizing.py:L1-L29]
[src/digitalmodel/foam_system/workflow.py:L104-L285]

Inventory policy: section 2 includes public function/class definitions in
all package Python files and explicit public class members. Re-exports have
one defining-source row. Constants, private helpers, nested local functions and
generated dataclass methods have no separate rows. Field defaults and function
signatures below describe implementation choices, not qualified design values.
[scripts/docs/check_agent_pack_functions.py:L1-L10]

## 2. Inputs and outputs

The table records exact Python fields or signatures. Required fields have no
assignment; explicit assignments are software defaults. Dataclass fields are
also the result schema when a calculation returns that class. The method and
validation notes following the table explain units and constraints. Property
rows show getter signatures; access those members as attributes.

| Public symbol | Fields or call signature | Output contract | Evidence |
| --- | --- | --- | --- |
| `LibraryEntry` | `key: str; criterion: FoamCriterion; application: str; verify_against_source: bool` | Dataclass record; fields shown at left. | [src/digitalmodel/foam_system/criteria_library.py:L76-L83] |
| `load_criteria_library` | `load_criteria_library(path: Path \| None=None)` | dict[str, LibraryEntry] | [src/digitalmodel/foam_system/criteria_library.py:L86-L116] |
| `get_criterion` | `get_criterion(key: str, path: Path \| None=None)` | FoamCriterion | [src/digitalmodel/foam_system/criteria_library.py:L119-L132] |
| `list_criteria` | `list_criteria(path: Path \| None=None)` | tuple[LibraryEntry, ...] | [src/digitalmodel/foam_system/criteria_library.py:L135-L138] |
| `Citation` | `standard: str; edition: str; clause: str; note: str = ''` | Dataclass record; fields shown at left. | [src/digitalmodel/foam_system/sizing.py:L58-L78] |
| `Citation.label` | `Citation.label(self)` | str | [src/digitalmodel/foam_system/sizing.py:L76-L78] |
| `FoamCriterion` | `key: str; application_rate_lpm_per_m2: float; discharge_time_min: float; citation: Citation; minimum_flow_lpm: float = 0.0` | Dataclass record; fields shown at left. | [src/digitalmodel/foam_system/sizing.py:L84-L104] |
| `ProtectedArea` | `name: str; area_m2: float; criterion: FoamCriterion` | Dataclass record; fields shown at left. | [src/digitalmodel/foam_system/sizing.py:L112-L143] |
| `ProtectedArea.solution_flow_lpm` | `ProtectedArea.solution_flow_lpm(self)` | float | [src/digitalmodel/foam_system/sizing.py:L136-L139] |
| `ProtectedArea.solution_volume_l` | `ProtectedArea.solution_volume_l(self)` | float | [src/digitalmodel/foam_system/sizing.py:L141-L143] |
| `HoseStream` | `name: str; flow_lpm: float; count: int = 1; duration_min: float = 0.0; citation: Citation \| None = None` | Dataclass record; fields shown at left. | [src/digitalmodel/foam_system/sizing.py:L146-L168] |
| `HoseStream.total_flow_lpm` | `HoseStream.total_flow_lpm(self)` | float | [src/digitalmodel/foam_system/sizing.py:L166-L168] |
| `FoamDemandResult` | `per_area: tuple[ProtectedArea, ...]; demand_policy: str; governing_area: str; governing_area_flow_lpm: float; hose_flow_lpm: float; design_solution_flow_lpm: float; hose_streams: tuple[HoseStream, ...] = ()` | Dataclass record; fields shown at left. | [src/digitalmodel/foam_system/sizing.py:L171-L179] |
| `foam_demand` | `foam_demand(areas: list[ProtectedArea], hose_streams: Iterable[HoseStream] \| None=None, demand_policy: str='max')` | FoamDemandResult | [src/digitalmodel/foam_system/sizing.py:L182-L223] |
| `ConcentrateResult` | `concentration_percent: float; reserve_percent: float; area_concentrate_l: float; hose_concentrate_l: float; base_concentrate_l: float; reserve_concentrate_l: float; total_concentrate_l: float; injection_rate_lpm: float; concentrate_area: str = ''; warnings: tuple[str, ...] = ()` | Dataclass record; fields shown at left. | [src/digitalmodel/foam_system/sizing.py:L241-L252] |
| `concentrate_quantity` | `concentrate_quantity(demand: FoamDemandResult, concentration_percent: float, reserve_percent: float=0.0, hose_streams: list[HoseStream] \| None=None)` | ConcentrateResult | [src/digitalmodel/foam_system/sizing.py:L255-L340] |
| `Proportioner` | `min_solution_flow_lpm: float; max_solution_flow_lpm: float; max_concentrate_flow_lpm: float \| None = None; rated_concentration_percent: float \| None = None` | Dataclass record; fields shown at left. | [src/digitalmodel/foam_system/sizing.py:L346-L372] |
| `ProportionerCheck` | `design_solution_flow_lpm: float; injection_rate_lpm: float; utilization_percent: float; solution_flow_ok: bool; concentrate_flow_ok: bool; concentration_match_ok: bool; ok: bool; messages: tuple[str, ...]; concentration_percent: float \| None = None; concentration_established: bool = True` | Dataclass record; fields shown at left. | [src/digitalmodel/foam_system/sizing.py:L375-L386] |
| `proportioner_check` | `proportioner_check(proportioner: Proportioner, design_solution_flow_lpm: float, injection_rate_lpm: float, concentration_percent: float \| None=None)` | ProportionerCheck | [src/digitalmodel/foam_system/sizing.py:L389-L476] |
| `pipe_velocity_m_s` | `pipe_velocity_m_s(flow_lpm: float, diameter_mm: float)` | float | [src/digitalmodel/foam_system/sizing.py:L482-L489] |
| `hazen_williams_headloss_m` | `hazen_williams_headloss_m(flow_lpm: float, length_m: float, diameter_mm: float, c_factor: float=120.0)` | float | [src/digitalmodel/foam_system/sizing.py:L492-L516] |
| `darcy_weisbach_headloss_m` | `darcy_weisbach_headloss_m(flow_lpm: float, length_m: float, diameter_mm: float, roughness_mm: float=0.045, kinematic_viscosity_m2_s: float=1e-06)` | float | [src/digitalmodel/foam_system/sizing.py:L524-L556] |
| `darcy_weisbach_regime` | `darcy_weisbach_regime(flow_lpm: float, diameter_mm: float, kinematic_viscosity_m2_s: float=1e-06)` | str | [src/digitalmodel/foam_system/sizing.py:L559-L587] |
| `PipeRun` | `from_node: str; to_node: str; length_m: float; diameter_mm: float; equivalent_length_m: float = 0.0` | Dataclass record; fields shown at left. | [src/digitalmodel/foam_system/sizing.py:L593-L613] |
| `Terminal` | `node: str; flow_lpm: float; required_pressure_bar: float; elevation_m: float = 0.0` | Dataclass record; fields shown at left. | [src/digitalmodel/foam_system/sizing.py:L616-L634] |
| `Pump` | `node: str; rated_flow_lpm: float; rated_head_m: float; elevation_m: float = 0.0` | Dataclass record; fields shown at left. | [src/digitalmodel/foam_system/sizing.py:L637-L650] |
| `RunResult` | `from_node: str; to_node: str; flow_lpm: float; velocity_m_s: float; headloss_m: float; regime: str = ''` | Dataclass record; fields shown at left. | [src/digitalmodel/foam_system/sizing.py:L653-L660] |
| `TerminalResult` | `node: str; flow_lpm: float; path: tuple[str, ...]; friction_headloss_m: float; static_head_m: float; pressure_head_m: float; required_pump_head_m: float` | Dataclass record; fields shown at left. | [src/digitalmodel/foam_system/sizing.py:L663-L671] |
| `HydraulicsResult` | `method: str; runs: tuple[RunResult, ...]; terminals: tuple[TerminalResult, ...]; total_flow_lpm: float; governing_terminal: str; required_pump_head_m: float; pump_head_margin_m: float; pump_head_margin_percent: float; pump_flow_margin_lpm: float; pump_head_ok: bool; pump_flow_ok: bool; max_velocity_m_s: float; warnings: tuple[str, ...] = ()` | Dataclass record; fields shown at left. | [src/digitalmodel/foam_system/sizing.py:L674-L688] |
| `solve_tree_network` | `solve_tree_network(pump: Pump, runs: list[PipeRun], terminals: list[Terminal], method: str='hazen_williams', hazen_williams_c: float=120.0, roughness_mm: float=0.045, kinematic_viscosity_m2_s: float=1e-06, density_kg_m3: float=1000.0)` | HydraulicsResult | [src/digitalmodel/foam_system/sizing.py:L691-L832] |
| `PumpRedundancyCriteria` | `standard: str; edition: str; status: str; required_independent_systems: int; capacity_fraction: float; citation: Citation` | Dataclass record; fields shown at left. | [src/digitalmodel/foam_system/pump_redundancy.py:L107-L146] |
| `PumpRedundancyCriteria.require` | `PumpRedundancyCriteria.require(self, *, allow_test_criteria: bool=False)` | PumpRedundancyCriteria | [src/digitalmodel/foam_system/pump_redundancy.py:L138-L146] |
| `get_pump_criteria` | `get_pump_criteria(key: str, path: Path \| None=None)` | PumpRedundancyCriteria | [src/digitalmodel/foam_system/pump_redundancy.py:L197-L218] |
| `FireWaterDemand` | `flow_lpm: float; head_m: float; citation: Citation` | Dataclass record; fields shown at left. | [src/digitalmodel/foam_system/pump_redundancy.py:L225-L250] |
| `FireWaterDemand.from_units` | `FireWaterDemand.from_units(cls, *, flow: float, flow_unit: str, head: float, head_unit: str, citation: Citation)` | FireWaterDemand | [src/digitalmodel/foam_system/pump_redundancy.py:L238-L250] |
| `FireWaterPumpSystem` | `name: str; flow_lpm: float; head_m: float; common_mode: Mapping[str, str]; citation: Citation` | Dataclass record; fields shown at left. | [src/digitalmodel/foam_system/pump_redundancy.py:L254-L304] |
| `FireWaterPumpSystem.from_units` | `FireWaterPumpSystem.from_units(cls, *, name: str, flow: float, flow_unit: str, head: float, head_unit: str, common_mode: Mapping[str, str], citation: Citation)` | FireWaterPumpSystem | [src/digitalmodel/foam_system/pump_redundancy.py:L284-L304] |
| `independent` | `independent(a: FireWaterPumpSystem, b: FireWaterPumpSystem)` | bool | [src/digitalmodel/foam_system/pump_redundancy.py:L307-L318] |
| `PumpSystemCheck` | `name: str; required_flow_lpm: float; flow_lpm: float; flow_ok: bool; head_ok: bool` | Dataclass record; fields shown at left. | [src/digitalmodel/foam_system/pump_redundancy.py:L325-L338] |
| `PumpSystemCheck.qualifies` | `PumpSystemCheck.qualifies(self)` | bool | [src/digitalmodel/foam_system/pump_redundancy.py:L333-L334] |
| `PumpSystemCheck.flow_margin_lpm` | `PumpSystemCheck.flow_margin_lpm(self)` | float | [src/digitalmodel/foam_system/pump_redundancy.py:L337-L338] |
| `PumpRedundancyResult` | `demand: FireWaterDemand; criteria: PumpRedundancyCriteria; systems: tuple[FireWaterPumpSystem, ...]; checks: tuple[PumpSystemCheck, ...]; independent_set: tuple[str, ...]; common_mode_pairs: tuple[tuple[str, str, tuple[str, ...]], ...] = field(default_factory=tuple)` | Dataclass record; fields shown at left. | [src/digitalmodel/foam_system/pump_redundancy.py:L342-L373] |
| `PumpRedundancyResult.required_flow_lpm` | `PumpRedundancyResult.required_flow_lpm(self)` | float | [src/digitalmodel/foam_system/pump_redundancy.py:L353-L355] |
| `PumpRedundancyResult.independent_count` | `PumpRedundancyResult.independent_count(self)` | int | [src/digitalmodel/foam_system/pump_redundancy.py:L358-L359] |
| `PumpRedundancyResult.meets_requirement` | `PumpRedundancyResult.meets_requirement(self)` | bool | [src/digitalmodel/foam_system/pump_redundancy.py:L362-L366] |
| `PumpRedundancyResult.shortfall` | `PumpRedundancyResult.shortfall(self)` | int | [src/digitalmodel/foam_system/pump_redundancy.py:L369-L373] |
| `screen_pump_redundancy` | `screen_pump_redundancy(demand: FireWaterDemand, systems: Sequence[FireWaterPumpSystem], criteria: PumpRedundancyCriteria, *, allow_test_criteria: bool=False)` | PumpRedundancyResult | [src/digitalmodel/foam_system/pump_redundancy.py:L376-L450] |
| `router` | `router(cfg: dict)` | dict | [src/digitalmodel/foam_system/workflow.py:L104-L285] |

Table 1. Public definitions, including methods and properties.

Units follow field suffixes: m2, L/min, min, L, m, mm, bar, kg/m3 and m2/s.
Percentages are entered as percentages, not fractions. Network head is metres
of the supplied solution; velocities are m/s. Citation requires nonempty
standard, edition and clause text; note is optional. This checks text presence,
not the cited document. Criterion rate/time and protected area must be positive;
the criterion minimum flow must be nonnegative. Criterion and proportioner
numbers are checked with `digitalmodel.common.validate`, so booleans, None,
text, NaN, infinities, complex and timedelta values are refused.
Hose flow and duration must be positive and count at least one. Proportioner
requires an ordered nonnegative flow envelope and a rated concentration in (0, 100) %.
[src/digitalmodel/foam_system/sizing.py:L58-L168]
[src/digitalmodel/foam_system/sizing.py:L346-L372]

Pipe lengths are nonnegative, diameters positive, terminal flows positive,
terminal pressure nonnegative, and pump flow/head positive. Other validation is
local to each call, rather than a common finite-value/unit system. The library
requires schema_version=1, nonempty criteria, explicit boolean verification flags,
application text and a standard, edition and clause. Each identifier must be
nonblank text or a finite number. The loader rejects booleans, dates, collections
and non-finite placeholders before selecting a rate. Unknown keys raise ValueError.
The library lists entries in key order and propagates file errors.
[src/digitalmodel/foam_system/sizing.py:L593-L650]
[src/digitalmodel/foam_system/criteria_library.py:L86-L188]

The router takes a mutable cfg dictionary under foam_system_sizing. It requires
criteria or criteria_library, protected_areas and concentrate concentration;
proportioner and hydraulics are optional. It returns the same cfg with nested
results and CSV locations. Library/inline collisions and repeated library keys
are rejected. An inline criterion carries an optional `minimum_flow_lpm`
(default 0), so a library criterion written out with `dataclasses.asdict`
keeps its monitor minimum; a field the criterion cannot hold, or a `key` that
differs from the mapping key, is refused. Inline criterion keys and each
protected area's `criterion` must be text: YAML reads `1` and `"1"` as two
keys, so a numeric key is refused rather than turned into `"1"`. Hydraulic nodes accept numbered identifiers.
An omitted pump node defaults to `PUMP`. Run endpoints and terminal nodes are
required. Null, blank and boolean identifiers are rejected. Under max, the
smallest fire plus hose flow governs the proportioner minimum.
Private helpers select the output path relative to the configuration file.
[src/digitalmodel/foam_system/workflow.py:L104-L285]
[src/digitalmodel/foam_system/workflow.py:L291-L378]
[src/digitalmodel/foam_system/workflow.py:L442-L490]
[src/digitalmodel/foam_system/workflow.py:L512-L531]

The pump redundancy screen takes a cited demand (L/min, m), cited pump
systems (flow deliverable at the stated head, and a common-mode map) and
edition-keyed criteria (count `N`, fraction `f`). Flow and head must be
finite and positive; every system shall declare the same non-empty
common-mode categories; common-mode identifiers are matched with case
and inner spacing ignored (F7, #7993); names must be unique; at most 16 systems are
screened. Superseded criteria are refused without `allow_test_criteria=True`.
The bundled `s_dp_001_1996_rev2` entry is the issue-supplied regression value
from #3821, not a verified design criterion.
[src/digitalmodel/foam_system/pump_redundancy.py:L1-L33]
[src/digitalmodel/foam_system/pump_redundancy.py:L376-L450]

## 3. Method and governing sources

Area solution flow is the larger of area times application rate and the criterion minimum. Demand selects the maximum
area flow or sums all flows, then adds concurrent hoses. Concentrate quantity
uses the maximum area **volume** under max policy, or summed volumes under sum
policy. Thus the flow-governing and volume-governing areas can differ. Hose
volume is added separately; reserve multiplies the entire base concentrate.
Injection rate uses design solution flow and concentration. Concentration must
lie strictly between zero and one hundred; reserve must be nonnegative.
[src/digitalmodel/foam_system/sizing.py:L182-L340]

Proportioner checks compare the duty against supplied flow, concentrate-flow
and concentration ratings. The required injection is the design flow times the
given concentration, or the rated concentration when none is given; with
neither, `concentration_established` and `ok` are False. A missing concentrate
flow rating leaves that check true; that does not establish vendor suitability. Tree hydraulics sums downstream
terminal flows, adds path friction, elevation difference and terminal pressure
head, then selects the maximum required head. Pump head and flow margins are
separate checks. The topology rejects duplicate feeds, disconnected nodes,
cycles and duplicate terminals. No network balancing iteration is performed.
[src/digitalmodel/foam_system/sizing.py:L346-L476]
[src/digitalmodel/foam_system/sizing.py:L691-L832]

Pipe friction uses the implemented Hazen-Williams or Darcy-Weisbach expression;
the latter selects laminar or explicit turbulent friction by Reynolds number.
Gravity, fluid properties, roughness and friction parameters are software inputs
or defaults, not values independently qualified here. The source restricts use
to water-like solution screening and excludes loops and eductor losses.
[src/digitalmodel/foam_system/sizing.py:L19-L29]
[src/digitalmodel/foam_system/sizing.py:L482-L587]

| Topic | Status | Evidence needed before engineering use |
| --- | --- | --- |
| Application rates and durations | NOT_EVALUATED | Governing edition, clause, fuel and discharge-device applicability. |
| Shipped criteria library | NOT_EVALUATED | Independently confirm each selected value and its verification flag against the governing source. |
| Concentration and reserve policy | NOT_EVALUATED | Qualified product data and applicable reserve requirements. |
| Hydraulic applicability | NOT_EVALUATED | Fluid properties, losses, topology and vendor operating curves for the intended system. |

Table 2. The implementation is the source for software behavior. No primary
engineering publication was independently qualified for this pack; licensed
criteria values are not reproduced. Citation labels alone do not close these gaps.

## 4. Worked examples and regression examples

This synthetic arithmetic example is unrelated to a fire-protection criterion.
Choose area 10 m2, rate 2 L/min/m2 and duration 5 min. Independently, flow is
10 times 2 = 20 L/min and volume is 20 times 5 = 100 L. At a synthetic
5 percent concentration the base concentrate is 5 L; an equal reserve gives
10 L total and injection is 1 L/min. Citation text identifies the synthetic basis.

```python
from digitalmodel.foam_system.sizing import (
    Citation, FoamCriterion, ProtectedArea, concentrate_quantity, foam_demand,
)

criterion = FoamCriterion("synthetic", 2.0, 5.0, Citation("Synthetic arithmetic", "1", "section 4"))
area = ProtectedArea("synthetic area", 10.0, criterion)
demand = foam_demand([area])
quantity = concentrate_quantity(demand, concentration_percent=5.0, reserve_percent=100.0)
print(demand.design_solution_flow_lpm, quantity.total_concentrate_l)
```

Expected printed values: `20.0 10.0`. The documentation test executes this block
and checks flow, base/total quantity and injection against the hand calculation.

## 5. QA gates and executable checks

Run with the declared test dependencies available; scratch outputs belong under
TMPDIR. The shared AST checker requires no package imports or engineering solver.

```bash
uv run --no-project --with pytest python -m pytest \
  tests/fire_safety tests/docs/test_screening_agent_packs.py \
  tests/docs/test_agent_pack_functions.py tests/docs/test_digitalmodel_routing_contract.py \
  -q -rA -p no:cacheprovider --basetemp="$TMPDIR/foam-pack-tests"
uv run --no-project python scripts/docs/check_agent_pack_functions.py \
  --pack src/digitalmodel/foam_system/docs/agent-pack.md
```

The screening pack tests check registry uniqueness, ten-section form, locator
bounds, real-package inventories, the executed example and CLI rejection of
added source definitions and stale rows in temporary copies. Inventory equality
checks documentation identity; it does not authenticate engineering criteria.
`tests/docs/test_screening_agent_packs.py`

## 6. Known failure modes and pitfalls

- Maximum-flow demand does not select maximum-volume concentrate duty. Treat
  the two governing quantities independently. Demand retains every supplied hose
  stream, including those from an iterator. Concentrate sizing uses those streams
  by default and rejects an explicit list that differs.
  [src/digitalmodel/foam_system/sizing.py:L182-L340]
- Verify the citation against the governing edition and application. A valid
  identifier alone cannot establish whether the rate applies.
  [src/digitalmodel/foam_system/sizing.py:L58-L168]
- Hydraulic terminals are supplied separately from protected-area demand. The
  caller must establish scenario consistency. Rated head is a single value,
  not a pump curve; no loop solver, transient calculation or eductor model is
  present. Optional checks can be absent from router results.
  [src/digitalmodel/foam_system/workflow.py:L110-L149]
  [src/digitalmodel/foam_system/sizing.py:L691-L832]
- Library verification flags append a warning to citation notes rather than
  preventing calculation. CSV writes create output directories and can replace
  existing files; choose an appropriate output directory.
  [src/digitalmodel/foam_system/criteria_library.py:L141-L188]
  [src/digitalmodel/foam_system/workflow.py:L512-L545]

## 7. Lessons log

A complete citation string and a passing arithmetic test are different evidence
from a qualified design input. Preserve library warnings in downstream outputs.
Tests first exposed the absent pack; the existing corrosion checker provides a
shared definition of public inventory instead of a second parsing convention.

## 8. Maintenance and review

The maintainers own this pack. When definitions change, update section 2 and
run the checker; when equations or validation change, review sections 3 and 6.
A reissue adds a revision-history row. Engineering review must establish the
unverified items in section 3 before a screening output supports design use.

## 9. Dependencies and other implementations

The calculation module uses Python math and dataclasses. The criteria loader
adds PyYAML; the router uses CSV and pathlib and calls the same calculation
functions. Initializer re-exports do not add definitions. No independent solver
comparison is supplied by this pack.
[src/digitalmodel/foam_system/sizing.py:L31-L34]
[src/digitalmodel/foam_system/criteria_library.py:L34-L43]
[src/digitalmodel/foam_system/workflow.py:L75-L98]
[src/digitalmodel/foam_system/__init__.py:L1-L17]

Existing operating guidance: `docs/domains/fire_safety/foam-system-sizing.md`.
Routing: `docs/registry/module-routing.yaml`, module foam_system, agent_pack.

## 10. Coverage and open items

The focused software tests cover sizing, criterion loading and router output.
New documentation tests cover inventory drift, source locators, registration and
synthetic arithmetic. These tests do not establish source-table correctness,
physical fire performance, product approval, hydraulic calibration or full-system
code compliance. Those remain NOT_EVALUATED; no runtime algorithm is changed.
