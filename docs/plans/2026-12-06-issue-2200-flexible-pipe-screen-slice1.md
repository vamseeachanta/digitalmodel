# Plan for #2200: flexible pipe screen, first slice with caller-supplied reduction factors

> Status: draft for adversarial review
> Complexity: T2
> Issue: https://github.com/vamseeachanta/digitalmodel/issues/2200
> Basis: engineering-basis ruling recorded 6 Dec 2026 (item 1)

## Scope and basis

The ruling (item 1) directs:

- The proportional intact-wire-area method is withdrawn. No armour capacity will be derived from a broken-wire count.
- Both reduction factors become mandatory caller inputs with no default.
- API RP 17B and API Spec 17J are not cited at clause level until an edition is held. Designations may appear; no edition, clause, table or numeric value from either document will be written into code, data or tests.
- The research note `docs/research/ffs-unbonded-flexible-pipe-integrity-screen.md` stays background only. It is not a method source and will not be edited.

"Both reduction factors" are the pair in section 10 of the research note, per the follow-up direction on the ruling: (a) the stress-concentration or load-sharing factor named at `:117`, and (b) the corrosion-fatigue life reduction factor named at `:118`. Because the proportional intact-wire-area relation that factor (a) modified is withdrawn, factor (a) will amplify the tensile demand (value not less than 1) and the comparison will be made against a remaining tensile capacity that the caller establishes and sources; no capacity is derived from a wire count. Factor (b) will reduce the design fatigue life (value greater than 0 and not greater than 1) when the annulus is flooded. This reading remains flagged for the adversarial review.

Common rule: a check whose caller input is absent returns NOT_EVALUATED, never a pass. In this slice the overall disposition is NOT_EVALUATED in every case, with the shared action ESCALATE, because no qualified mapping from evidence to MONITOR, REPAIR or REPLACE is held (16 Nov 2026 stop note and 12 Oct 2026 method review on the issue).

## Current state on main (verified at ce89ccd5)

- `docs/research/ffs-unbonded-flexible-pipe-integrity-screen.md:3` describes the note as a research screen, not an implementation. `:14` records that the allowable broken-wire fraction and the corrosion-fatigue life reduction factor have no public basis. `:117` proposes the proportional loss of intact-wire area with a user factor (now withdrawn by the ruling). `:118` proposes the corrosion-fatigue factor as a user input. `:119` proposes "annulus vent blocked or not connected" as a first-class input. `:133` records that current editions of API RP 17B and API Spec 17J were not opened.
- `tests/docs/test_ffs_unbonded_flexible_pipe_integrity_screen.py` pins the note text; the note will not change.
- No flexible-pipe integrity module exists under `src/digitalmodel/asset_integrity/` (directory listing at ce89ccd5). `src/digitalmodel/subsea/flexible_pipes/design_checks_17J.py` holds design-side checks and is not an FFS screen.
- `src/digitalmodel/asset_integrity/assessment/ffs_decision.py:78-93` defines the shared `Verdict` set (ACCEPT, MONITOR, DERATE, REPAIR, REPLACE, ESCALATE). `:96-102` `AssetClass` and `:160-182` `ASSET_CLASSES` hold pressure, pipeline, tank, mooring_chain, hull_plating and jacket_member only. `:105-111` `DecisionBands` defaults (monitor band 0.05, de-rate floor 0.50, repair life 2.0 yr) are the pressure-class values; `:342-460` `decide` applies them through the band tree.
- `src/digitalmodel/asset_integrity/data/ffs_offering_catalog.yml:69` lists `api-rp-17b` by designation without an edition. `:123` `flexible-pipe-screen: {status: planned, issue: 2200}`. `:241-245` three unbonded flexible pipe rows, all `status: planned`, engine `flexible-pipe-screen`.
- `src/digitalmodel/asset_integrity/offering_catalog.py:258-306` `_check_engine`: status `engine` needs an importable `module`; `planned` needs an `issue`. `:378-400` `_check_row_status`: a row is never stronger than its strongest engine, and a `planned` row needs a planned engine or its own `issue`. `:16-17` the `render` CLI regenerates the page and capability map.
- `docs/domains/asset-integrity/ffs-offering-catalog.md:100-102` renders the three rows as planned; `:152-162` coverage summary (engine 28, planned 25, total 78). `docs/capability-map/capabilities-added.yml:83` renders `flexible-pipe-screen: {status: planned, issue: 2200}`.
- Guards: `tests/asset_integrity/test_offering_catalog.py:78-79` (engine entries), `:98-108` (status semantics), `:124-135` (page summary counts); `tests/asset_integrity/test_offering_catalog_render.py:36` (rendered page equals committed page).

Callers: the new module has no callers on main. The catalog loader `offering_catalog.load` and its checks are the only consumers of the catalog rows that change; `check_engines(import_modules=True)` will import the new module.

Open pull requests: none touches these files (open PRs 4564, 4598, 4604 and 4606 were checked by changed-file list; 4604 touches `subsea/flexible_pipes/static_configuration.py`, which this plan does not change).

## Proposed change

1. New module `src/digitalmodel/asset_integrity/flexible_pipe_screen.py`. Docstring: evidence intake and supplied-factor comparisons for unbonded flexible pipe; the proportional intact-wire-area method is withdrawn; API RP 17B and API Spec 17J are named by designation only; the research note is background only; no disposition is issued.
2. `SuppliedFactor` frozen dataclass: `value: float`, `source: str`, both without defaults. `value` must be finite and greater than 0; each use site will apply its own bound (load-sharing factor not less than 1, life reduction factor not greater than 1) and raise `ValueError` outside it; `source` must be non-empty text naming the document and locator the caller relies on. Booleans and strings for `value` raise `ValueError`.
3. `FlexiblePipeEvidence` frozen dataclass, all fields required and `Optional` (None means not established): `pipe_id: str`, `outer_sheath_breach: bool | None`, `annulus_flooded: bool | None`, `annulus_vent_blocked: bool | None`, `armour_wires_total: int | None`, `armour_wires_broken: int | None`, `remaining_tensile_capacity_kn: float | None` (caller-established remaining capacity of the damaged armour, with its basis stated by the caller; never derived here), `remaining_capacity_source: str | None`, `tensile_demand_kn: float | None`, `design_fatigue_life_yr: float | None`, `service_time_yr: float | None`, `armour_load_sharing_factor: SuppliedFactor | None`, `corrosion_fatigue_life_reduction_factor: SuppliedFactor | None`. Wire counts are recorded as evidence only; the consistency identity `0 <= broken <= total` raises `ValueError` when violated.
4. `screen_flexible_pipe(evidence) -> FlexiblePipeScreenResult` with two checks:
   - `armour_capacity`: NOT_EVALUATED when the remaining capacity, its source, the demand or the load-sharing factor is absent. Otherwise amplified demand = factor x demand (kN), compared with the caller's remaining capacity: WITHIN_SUPPLIED_LIMIT when remaining capacity >= amplified demand, EXCEEDS_SUPPLIED_LIMIT otherwise. The wire count never enters this arithmetic.
   - `flooded_annulus_life`: NOT_EVALUATED when `annulus_flooded` is None, or is False (dry-annulus life is not re-evaluated by this screen), or when the design life, service time or life factor is absent. Otherwise reduced life = factor x design life (yr) and remaining = reduced life - service time: WITHIN_SUPPLIED_LIMIT when remaining >= 0, EXCEEDS_SUPPLIED_LIMIT otherwise.
   - Flags: `OUTER_SHEATH_BREACH_REPORTED`, `ANNULUS_VENT_BLOCKED`, `ANNULUS_STATE_UNKNOWN` and `WIRE_BREAKS_REPORTED` are reported as evidence flags.
   - Result fields: `pipe_id`, `checks` (id, status, values with units, factor source echoed), `flags`, `disposition = "NOT_EVALUATED"`, `action = Verdict.ESCALATE` from `ffs_decision`, `citations = ()`, and a fixed `limitations` text stating that a supplied-limit comparison is not an acceptance and that carcass collapse and pressure-sheath modes are not screened.
5. Decision wiring: the module imports the shared `Verdict` from `ffs_decision` and only ever emits `Verdict.ESCALATE`. A `flexible_pipe` entry in `ASSET_CLASSES` is deferred: adding one at `ffs_decision.py:160-182` would attach the pressure-class `DecisionBands` defaults (`:105-111`) to flexible pipe through `decide`, which is a default with no source and contrary to the ruling. `ffs_decision.py` will not change in this slice.
6. Catalog `src/digitalmodel/asset_integrity/data/ffs_offering_catalog.yml:123`: `flexible-pipe-screen: {module: asset_integrity.flexible_pipe_screen, status: engine, issue: 2200, caveat: "evidence intake and caller-supplied factor comparisons only; disposition NOT_EVALUATED; no clause-level citation"}`. The caveat contains no percentage or millimetre value, so `check_no_licensed_thresholds` is unaffected.
7. Catalog rows `:243` (outer sheath damage / annulus flooding) and `:244` (tensile armour wire corrosion / rupture) change from `status: planned` to `status: engine` and gain the row caveat "supplied-factor comparison only; disposition NOT_EVALUATED"; row `:244` adds "end-fitting fatigue not screened". Row `:245` (carcass collapse, pressure sheath creep / rupture) stays `planned` and gains `issue: 2200`, which `_check_row_status` (`offering_catalog.py:391-395`) requires once the engine is no longer planned.
8. Regenerate `docs/domains/asset-integrity/ffs-offering-catalog.md` and `docs/capability-map/capabilities-added.yml` with `python -m digitalmodel.asset_integrity.offering_catalog render`. Expected summary change: engine 28 to 30, planned 25 to 23, total 78 unchanged; rows `:100-101` change to `engine`.

## Tests, red then green

New file `tests/asset_integrity/test_flexible_pipe_screen.py`. All numbers are synthetic, exactly representable caller inputs, not engineering values. Each test fails on main because `digitalmodel.asset_integrity.flexible_pipe_screen` does not exist (ImportError at collection); the reason each passes is given per test.

1. `test_reduction_factors_have_no_defaults`: `dataclasses.fields(FlexiblePipeEvidence)` and `fields(SuppliedFactor)` all have `MISSING` default and default factory. Passes after steps 2 and 3.
2. `test_missing_armour_factor_is_not_evaluated`: remaining capacity 1000 kN (with source) and demand 700 kN supplied, load-sharing factor None; `armour_capacity` status NOT_EVALUATED. Passes after step 4.
3. `test_wire_break_count_alone_gives_no_capacity`: 40 of 50 wires broken, no factor; status NOT_EVALUATED, no reduced-capacity value and no intact-area fraction in the result values; flag `WIRE_BREAKS_REPORTED` present. Passes after step 4.
4. `test_supplied_load_sharing_factor_hand_check`: remaining capacity 1000 kN, factor 1.25; demand 700 kN gives amplified demand 875 kN, WITHIN_SUPPLIED_LIMIT with margin 125 kN; demand 850 kN gives 1062.5 kN, EXCEEDS_SUPPLIED_LIMIT with margin -62.5 kN. A missing remaining-capacity source gives NOT_EVALUATED. Repeating with a different broken-wire count leaves the result unchanged (count does not enter). Passes after step 4.
5. `test_flooded_annulus_without_life_factor_is_not_evaluated`: flooded, design life 20 yr, service 8 yr, factor None; NOT_EVALUATED. Passes after step 4.
6. `test_dry_or_unknown_annulus_is_not_evaluated`: `annulus_flooded` False and None both give NOT_EVALUATED; None adds `ANNULUS_STATE_UNKNOWN`. Passes after step 4.
7. `test_supplied_life_factor_hand_check`: 20 yr x 0.5 = 10 yr; service 8 yr gives remaining 2 yr, WITHIN_SUPPLIED_LIMIT; service 12 yr gives remaining -2 yr, EXCEEDS_SUPPLIED_LIMIT. Passes after step 4.
8. `test_disposition_is_never_a_pass`: parametrized over all-inputs-present, all-absent and mixed cases; `disposition == "NOT_EVALUATED"` and `action is Verdict.ESCALATE` in every case; no result field equals ACCEPT or MONITOR. Passes after step 4.
9. `test_invalid_factor_rejected`: parametrized `value` in 0, -0.1, NaN, infinity, True, "0.8" for either factor, plus 0.9 for the load-sharing factor and 1.5 for the life factor; `ValueError`. Passes after step 2.
10. `test_factor_requires_source_text`: empty or whitespace `source` raises `ValueError`; a supplied source is echoed in the check record. Passes after step 2.
11. `test_result_carries_no_standard_clause_citation`: `result.citations == ()`, and neither the result text nor the module source matches a clause pattern such as `17[BJ]` followed within 30 characters by a digit-dot-digit locator. Passes after steps 1 and 4.
12. `test_inconsistent_wire_counts_rejected`: broken 51 of total 50 and negative counts raise `ValueError`. Passes after step 3.

New test in `tests/asset_integrity/test_offering_catalog.py`:

13. `test_flexible_pipe_screen_engine_is_registered`: `cat.ffs["engines"]["flexible-pipe-screen"]` has status `engine`, module `asset_integrity.flexible_pipe_screen` and issue 2200; the carcass row stays `planned` with issue 2200. Fails on main because `:123` is `{status: planned, issue: 2200}` without a module. Passes after steps 6 and 7.

Existing guards expected green after step 8: `test_offering_catalog.py::test_engine_entries_are_consistent`, `::test_status_semantics`, `::test_page_summary_matches_catalog`; `test_offering_catalog_render.py::test_rendered_page_equals_committed_page_byte_for_byte`; `tests/docs/test_ffs_unbonded_flexible_pipe_integrity_screen.py` (note unchanged); `tests/asset_integrity/test_ffs_decision_asset_classes.py` (`ffs_decision.py` unchanged).

Verification command: `uv run pytest tests/asset_integrity/test_flexible_pipe_screen.py tests/asset_integrity/test_offering_catalog.py tests/asset_integrity/test_offering_catalog_render.py tests/docs/test_ffs_unbonded_flexible_pipe_integrity_screen.py -q`, then `python -m digitalmodel.asset_integrity.offering_catalog check`.

## Acceptance criteria

- No code path derives armour capacity from a wire count; the proportional intact-wire-area relation appears nowhere in the module.
- Both reduction factors are required caller inputs without defaults, each with a caller-stated source; any check lacking its inputs is NOT_EVALUATED.
- The screen never returns ACCEPT, MONITOR, REPAIR or REPLACE; disposition is NOT_EVALUATED and the action is ESCALATE.
- No edition, clause, table or numeric value from API RP 17B or API Spec 17J appears in the new module, its tests or the catalog changes.
- Catalog, page and capability map agree (`offering_catalog check` exits 0), and the 13 red tests pass.

## Out of scope and still blocked

- Evidence-to-verdict mapping (MONITOR / REPAIR / REPLACE): no qualified source is held; blocked on a basis ruling naming a method with applicability limits.
- Carcass collapse and pressure-sheath creep or rupture screens: no method; row stays planned.
- A `flexible_pipe` asset class in `ffs_decision`: deferred until class-specific decision bands have a source (see step 5).
- Validation against the six anonymised incident narratives in the research note: qualitative only and not held as a validation record in this repository; deferred.
- Durable workflow, registry row, example input and `ffs_report` output: deferred to a second slice once the first slice is merged.
- Clause-level citation of API RP 17B or API Spec 17J: blocked until an edition is held and readable.

## Risks

- The reading of "both reduction factors" (Scope and basis) follows the section 10 pair; how factor (a) applies once the wire-area relation is withdrawn is a plan choice, and the adversarial review should settle it before implementation.
- Catalog status `engine` could be read as a delivered integrity assessment. The engine caveat (rendered in the capability map, `offering_catalog.py:692`) and the NOT_EVALUATED disposition limit that reading. To show the limit on the page as well, rows `:243` and `:244` will carry the row caveat "supplied-factor comparison only; disposition NOT_EVALUATED", which the page renders (`offering_catalog.py:539-540`).
- A caller could supply a factor with a weak source. The screen records the source text but cannot judge it; the limitations text states that the comparison is only as good as the supplied factor.
- Double counting: the load-sharing factor is applied in addition to the caller's remaining capacity; `remaining_capacity_source` must state whether that capacity already includes stress concentration or load sharing, and the limitations text says so.
- The life check assumes flooding from the start of service and linear damage accumulation; neither is ruled, and the limitations text states both.

Generated with Claude Code
