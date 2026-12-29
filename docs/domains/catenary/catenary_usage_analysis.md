# Catenary Usage Analysis

**Rewritten:** 2026-12-26 against the current tree (#7600).
**Scope:** where the catenary code lives today, which API each caller should use,
and which tests cover it.

The 2025-10-03 analysis that this page replaces described a consolidation plan for
three catenary source trees. None of those trees exists now. Git history keeps the
earlier text: `git show beab8cd4c:docs/domains/catenary/catenary_usage_analysis.md`.

## Where the code lives

| Package | Contents | Use for |
| --- | --- | --- |
| `src/digitalmodel/marine_ops/marine_analysis/catenary/` | `solver.py` (`CatenarySolver`, `CatenaryInput`, `CatenaryResults`), `lazy_wave.py` (`LazyWaveSolver`, `LazyWaveConfiguration`), `multi_segment.py` (`solve_line`, `span_for_fairlead_tension`), `simplified.py` (`SimplifiedCatenarySolver`), `adapter.py` (dict-based `catenaryEquation`, `catenaryForces`) | Mooring-line and lazy-wave statics; the package `__init__.py` exports the solver, the lazy-wave classes and the adapter |
| `src/digitalmodel/subsea/catenary_riser/` | `simple_catenary.py` (`SimpleCatenaryAnalyzer`), `lazy_wave.py` (`LazyWaveAnalyzer`), `effective_weight.py`, `models.py`, `a01_catenary.py` (public A01 riser example, #3957), `cli.py`, `workflow.py`, `report.py` | Catenary riser screening, effective weight and the riser CLI |
| `src/digitalmodel/subsea/catenary_riser/legacy/` | `catenaryMethods.py`, `catenary_equation.py`, `catenary.py` (`Catenary.router`), plotting and OrcaFlex helpers | The YAML engine route; kept for existing configurations |
| `src/digitalmodel/subsea/mooring_analysis/catenary.py` | `CatenaryAnalyzer` (`solve_catenary`, `solve_for_horizontal_tension`), `LiftOffError` | Mooring-line geometry, tension and stiffness from an inextensible grounded catenary with series elastic stretch |
| `src/digitalmodel/riser/catenary_touchdown.py` | Closed-form catenary to the touchdown point and the Hetenyi beam on an elastic seabed (`catenary_top_tension`, `touchdown_moment` and others) | Touchdown-zone hand checks |
| `src/digitalmodel/marine_ops/marine_engineering/mooring_analysis/fpso_full_catenary.py` | Catenary setup helpers for the FPSO full mooring workflow | FPSO mooring workflow |

## Entry points

- **YAML engine:** `src/digitalmodel/engine.py` sends any input whose basename
  contains `catenary` to `subsea.catenary_riser.legacy.catenary.Catenary.router`.
  Base configurations are in `src/digitalmodel/base_configs/modules/catenary/`.
- **Python, mooring and lazy wave:**
  `from digitalmodel.marine_ops.marine_analysis.catenary import CatenarySolver, CatenaryInput`;
  `CatenarySolver().solve(CatenaryInput(...))` returns a `CatenaryResults` dataclass.
- **Python, dict-based legacy calls:** Only the force-input branch of `catenaryEquation`
  calls `subsea.catenary_riser.legacy.catenary_equation`. In the same adapter,
  `catenaryForces` computes the force components locally from weight per length, arc length and angle.

## Tests

| Code | Tests |
| --- | --- |
| `marine_ops/marine_analysis/catenary/` | `tests/marine_ops/marine_engineering/catenary/` (reference, multi-segment, integration, performance), `tests/marine_ops/marine_engineering/test_catenary_adapter.py`, `tests/marine_ops/marine_engineering/test_mooring_catenary.py`, `tests/marine_ops/marine_analysis/test_simplified_catenary_angle_audit_4278.py`, `tests/marine_ops/marine_analysis/test_catenary_non_finite_input_6248.py`, `tests/marine_ops/marine_analysis/test_simplified_catenary_non_finite_6473.py`, `tests/subsea/mooring_analysis/test_pinned_catenary_example.py` |
| `subsea/catenary_riser/` | `tests/subsea/catenary_riser/` (`test_catenary.py`, `test_catenary_riser.py`, `test_catenary_riser_unit.py`, `test_catenary_riser_cli.py`, `test_a01_catenary.py`), `tests/specialized/cli/test_catenary_riser_cli.py` |
| `subsea/mooring_analysis/catenary.py` | `tests/subsea/mooring_analysis/test_catenary_geometry.py`, `test_catenary_textbook_cases.py`, `test_catenary_grounded_audit_4278.py` |
| Lazy wave | `tests/test_lazy_wave_catenary.py` |

## Open points

- Three packages each solve a single-line catenary (`CatenarySolver`,
  `CatenaryAnalyzer`, `SimpleCatenaryAnalyzer`). A cross-check of the three on the
  same inputs is not established in this page.
- The other pages in `docs/domains/catenary/` record the 2025 consolidation work.
  They name paths that may no longer exist and are not reconciled here (#2755).
