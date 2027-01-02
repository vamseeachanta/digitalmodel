# Dynacard -- Sucker Rod Pump Analysis Toolkit

Dynacard is a sucker rod pump (SRP) analysis module. It converts a surface
dynamometer card to a downhole card, computes engineering quantities from it
(fluid load, pump fillage, CPIP, production, surface-unit loading) and returns
diagnostic labels as hypotheses.

What the evidence supports, claim by claim, is in [evidence.md](evidence.md).
In short: the downhole card, fillage and fluid load agree with a second
analysis program on four or five retained field captures. The RP 11L design
correlations reproduce three published worked examples. Classifier accuracy
on field wells is **NOT_EVALUATED**; classifier labels and confidence values
are hypotheses, not field diagnoses.

- Three surface-to-downhole solvers: Everitt-Jennings (default), Gibbs
  (comparison only) and a spatial finite-difference solver
  (unqualified; no parity record)
- Calculators built on a generic `BaseCalculator[T]` pattern
- Pydantic v2 data models

## Quickstart

```python
from digitalmodel.marine_ops.artificial_lift.dynacard import (
    DynacardAnalysisContext, CardData, RodSection, PumpProperties, SurfaceUnit,
    DynacardWorkflow,
)

# Build context
ctx = DynacardAnalysisContext(
    api14="WELL-001",
    surface_card=CardData(position=[...], load=[...]),
    rod_string=[RodSection(diameter=1.0, length=5000)],
    pump=PumpProperties(diameter=1.75, depth=5000),
    spm=10.0,
)

# Run full analysis (physics + calculations + diagnostics)
workflow = DynacardWorkflow(ctx)
results = workflow.run_full_analysis()

print(results.diagnostic_message)
print(results.pump_fillage)
print(results.inferred_production)
```

### Compare solvers

```python
workflow = DynacardWorkflow(ctx)
report = workflow.compare_solvers(allow_divergence=True)
print(report["within_threshold"])
print(report["comparisons"])  # per-solver metrics or error
```

### Individual calculators

Each calculator can be invoked independently via its convenience function:

```python
from digitalmodel.marine_ops.artificial_lift.dynacard import (
    calculate_gear_box_loading,
    calculate_power_consumption,
    calculate_rod_buckling,
)

gear_box = calculate_gear_box_loading(ctx)
power = calculate_power_consumption(ctx)
buckling = calculate_rod_buckling(ctx)
```

## Reproduce the canonical generator comparison

The corrected generator shapes and retrained classifier are retained. The
comparison used to check their geometry is available as
`benchmark.shape_comparison.prepare` and `loop_distance`. The reference is the
[CC0 diagnosis plate, version 1 (2020)](https://doi.org/10.17632/hnfwm9mjs6.1).
Only the load-card block is compared; the companion power trace is excluded.

Each coordinate axis is scaled using `(q - min(q)) / (max(q) - min(q))`.
A constant axis maps to zero. The polygon is closed, cumulative Euclidean
arc length is calculated, and linear interpolation produces equally spaced
samples. The distance is the smallest mean Euclidean separation across all
cyclic sample shifts and both traversal orders. The default sampling resolution
comes from the method in
[the generator-shape issue](https://github.com/vamseeachanta/digitalmodel/issues/1875);
it is a numerical resolution, not a physical coefficient.

### Worked calculation

For a unit square with vertices `(0,0), (1,0), (1,1), (0,1)`, the perimeter is
four. Eight samples therefore advance by half an edge. The expected samples,
calculated directly from the edges, are
`(0,0), (0.5,0), (1,0), (1,0.5), (1,1), (0.5,1), (0,1), (0,0.5)`.
Changing units to `x'=2x+7, y'=3y-4`, reversing traversal, or rotating the
vertex list leaves the normalised square unchanged up to sample order, giving
zero distance. These algebraic results are independent controls in
`test_shape_comparison.py`.

Run the following from the repository root to compare a generated gas card
with the retained plate, using seed zero as a reproducible example input:

```python
import json
from pathlib import Path

import numpy as np

from digitalmodel.marine_ops.artificial_lift.dynacard.benchmark.shape_comparison import (
    loop_distance,
    prepare,
)
from digitalmodel.marine_ops.artificial_lift.dynacard.card_generators import (
    generate_gas_interference_card,
)

fixture = Path("tests/marine_ops/artificial_lift/dynacard/testdata/plate_reference_cards.json")
cards = json.loads(fixture.read_text(encoding="utf-8"))["cards"]
references = {
    name: prepare(entry["position"], entry["load"])
    for name, entry in cards.items()
}
generated = generate_gas_interference_card(seed=0)
own_distance = loop_distance(
    references["gas_interference"], prepare(generated.position, generated.load)
)
loops = list(references.values())
separation = [
    loop_distance(a, b)
    for i, a in enumerate(loops)
    for b in loops[i + 1:]
]
print(f"Gas shape distance: {100 * own_distance:.1f}%")
print(f"Inter-class median: {100 * np.median(separation):.1f}%")
```

With `PYTHONPATH=src`, the answer is `Gas shape distance: 4.9%` and
`Inter-class median: 11.7%`, expressed as fractions of unit-axis length.
The unrounded gas distance is below the unrounded inter-class median.
This is a single-seed illustration; the shape regression checks multiple seeds,
nearest-exemplar identity, corner features and rod-part loop geometry.

Per-axis normalisation discards stroke, absolute load and aspect ratio.
Discrete phase alignment has finite sampling error for arbitrary starting
positions between samples. One reference per condition cannot establish
field diagnostic accuracy, and the geometric distance does not establish
the stochastic sand-abrasion signature; the existing texture test covers that
feature. Synthetic cross-validation remains synthetic separability.
No solver is required for this comparison.

## Architecture

The analysis pipeline follows a four-stage workflow orchestrated by `DynacardWorkflow`:

```
Surface Card --> [Physics Solver] --> Downhole Card
                                          |
                                          v
                                   [Calculations]
                                   (fluid load, CPIP, fillage, production)
                                          |
                                          v
                                    [Diagnostics]
                                    (classifier hypotheses; trained on
                                     synthetic cards, field accuracy
                                     NOT_EVALUATED)
```

### Module map

| File | Role |
|---|---|
| `models.py` | 30+ Pydantic v2 data classes (input, output, context) |
| `everitt_jennings/` | Default space-marching finite-difference solver (SPE 18189) |
| `physics.py` | Gibbs frequency-domain wave equation solver (comparison only) |
| `finite_difference.py` | Spatial finite differences (comparison only) |
| `calculations.py` | CPIP, pump fillage, fluid load, theoretical production |
| `corners.py` | Corner detection for pump card analysis |
| `diagnostics.py` | Card classifier trained on synthetic cards, and troubleshooting text; labels are hypotheses |
| `solver.py` | `DynacardWorkflow` orchestrator with router pattern |
| `base.py` | Generic `BaseCalculator[T]` abstract class |
| `constants.py` | Physical constants, conversions, diagnostic thresholds and legacy constants whose stated field calibration is not retained in the repository |
| `data_loader.py` | JSON file loading utilities |
| `exceptions.py` | 6-type custom exception hierarchy |

### Calculator catalog

| Calculator | Module | Output Model |
|---|---|---|
| `GearBoxLoadingCalculator` | `gear_box_loading.py` | `GearBoxLoadingAnalysis` |
| `PowerConsumptionCalculator` | `power_consumption.py` | `PowerConsumptionAnalysis` |
| `LiftCapacityCalculator` | `lift_capacity.py` | `LiftCapacityAnalysis` |
| `LoadRatioCalculator` | `load_analysis.py` | `LoadRatioAnalysis` |
| `PumpEfficiencyCalculator` | `pump_efficiency.py` | (efficiency metrics) |
| `CardGeometryCalculator` | `geometry.py` | `CardGeometryAnalysis` |
| `RodBucklingCalculator` | `rod_buckling.py` | `RodBucklingAnalysis` |
| `IdealCardCalculator` | `ideal_card.py` | `IdealCardAnalysis` |
| `TorqueBalanceCalculator` | `torque_balance.py` | `TorqueBalanceAnalysis` |

All calculators extend `BaseCalculator[T]` and follow the same pattern:
1. Accept a `DynacardAnalysisContext`
2. Validate inputs via inherited validation methods
3. Execute domain-specific calculations
4. Return a typed Pydantic result model

## Physics Solvers

### Gibbs (comparison only)

The coupled frequency-domain method propagates displacement and load through
ordered rod sections, using each section's properties and damping rate. See
[the equations, independent tests and worked example](gibbs-transfer.md).
Field diagnostic validity remains NOT_EVALUATED; the workflow default is
`everitt_jennings`.

Across five fixture wells with zero rod damping, 15 harmonics give median
1.3% and maximum 2.0% load nRMSE against the stored reference cards. The old
affine path measured 17.3% median. These are regression measurements, not
engineering acceptance limits. The per-fixture load nRMSE values are 0.52%,
1.74%, 1.34%, 2.03% and 0.39%; the last card excludes its repeated closing
sample from both the calculation and reference comparison.

No openly readable published worked example with tabulated card values was
found, so validation rests on (a) closed-form cases derived from the cited
equations and (b) the five stored reference cards. A published-example check
is NOT_EVALUATED. Neither evidence set establishes field diagnostic accuracy,
deviation or Coulomb-friction behaviour, or damping calibration.

```python
workflow = DynacardWorkflow(ctx, solver_method="gibbs")
```

### Finite Difference (comparison only)

For a single undamped rod, supply equal-length arrays of finite position
(in) and load (lbf) at equal time intervals over one cycle. Include at
least three distinct phases. Set `ctx.calc_params.fd_sampling` from the
acquisition timing. Matching readings alone cannot identify a repeated phase.

- `"endpoint_exclusive"` (default) keeps every pair, even when rounding
  makes the first and last readings identical.
- `"endpoint_inclusive"` applies when the last pair is taken one full period
  after the first, as with `np.linspace(0, 2 * np.pi, 100)`. The solver
  validates the final pair, omits it from the calculation and appends the
  first downhole pair on output. Select this explicitly for existing cards
  that include both ends, even if their readings match exactly.

The solver subtracts submerged rod weight once. It fits the centered
spatial differences and endpoint forces to each sampled harmonic so that
each cell advances the phase by `k Δx`, where `k` is angular frequency
divided by bar wave speed.

The solver requires at least two nodes and `k Δx < 2` at the highest
frequency bin. A coarser grid raises `PhysicsError`. In the comparison
above, the report retains the reference and Gibbs evidence, records the
finite-difference error and fails the gate. Without `allow_divergence=True`,
a failed gate raises `PhysicsError`.

The compression screen warns when any raw sample falls below −500 lbf,
before optional smoothing. At 12 strokes/min the 48-sample, 3,000 ft
fixture gives −547.86 lbf, 47.86 lbf below the limit. The 6,000 ft
fixtures give −517.66 lbf at 100 nodes and −516.07 lbf at 12 nodes.
The tests compare every load sample with a continuous bar calculation
derived from [Applied Mechanics of Solids §4.3.3](https://solidmechanics.org/Text/Chapter4_3/Chapter4_3.php)
in `test_fd_compression_at_eighth_harmonic`, `test_fd_long_rod_compression`
and `test_fd_roundoff_closure`.

With 96 rounded readings at distinct phases, the minimum is −537.05 lbf.
The 100-reading endpoint-inclusive case with an eleventh harmonic gives
−549.20 lbf. Both still warn after shifting the start by one sample.
`test_fd_rounded_cycle_retains_equal_readings_at_distinct_phases` checks
the rounded card by direct Fourier summation.

Peaks between samples and aliased frequencies remain unresolved.
Other rod configurations retain the legacy time stencil. Field accuracy
is not established. Use `everitt_jennings` for reported values.

For a card recorded from time zero through one full period, including
both endpoints, declare the sampling before solving or comparing cards.

```python
ctx.calc_params.fd_sampling = "endpoint_inclusive"
workflow = DynacardWorkflow(ctx, solver_method="finite_difference")
result = workflow.run_full_analysis()
```

If you reuse the context for a card without a repeated phase, reset
`ctx.calc_params.fd_sampling` to `"endpoint_exclusive"`.

For `dynacard cycle.json --solver finite_difference`, put
`"calc_params": {"fd_sampling": "endpoint_inclusive"}` alongside
`"cardData"` in the legacy JSON file when the last pair repeats the
first phase. Omit the setting or use `"endpoint_exclusive"` for distinct
phases. The legacy loader reads only `fd_sampling` from `calc_params`.

`TorqueBalanceCalculator` reads the same setting. With
`"endpoint_inclusive"` it drops the final pair before it checks that the
card covers both reversals. A final pair that copies the first pair
exactly is dropped under either setting.

In `test_fd_cli_legacy_sampling`, the 7,000 ft rod at 14 strokes/min
uses the legacy water density of 62.4 lb/ft³. The 48 distinct phases
and the same cycle with a declared closing pair both give −528.62 lbf,
28.62 lbf below the warning threshold. The CLI prints
`Buckling Detected: True` for both files.

## Exception Hierarchy

All exceptions inherit from `DynacardException` and carry structured error codes:

```
DynacardException
  +-- ValidationError      # Input data validation failures
  +-- PhysicsError         # Physics solver failures
  +-- NumericalError       # Math/numerical issues (NaN, division by zero)
  +-- ConfigurationError   # Invalid calculator configuration
  +-- ConvergenceError     # Iterative solver convergence failures
  +-- DataLoadError        # File/data loading failures
```

Factory functions are provided for common validation errors:

```python
from digitalmodel.marine_ops.artificial_lift.dynacard import (
    missing_data_error,
    invalid_value_error,
    array_length_mismatch_error,
)
```

## Key Data Models

| Model | Purpose |
|---|---|
| `DynacardAnalysisContext` | Top-level input: surface card, rod string, pump, surface unit, SPM |
| `CardData` | Position and load arrays representing a dynamometer card |
| `RodSection` | Single rod section: diameter, length, material properties |
| `PumpProperties` | Pump diameter, depth, tubing properties |
| `SurfaceUnit` | Pumping unit geometry (K, I, A, C, P dimensions) |
| `AnalysisResults` | Aggregated output from full workflow |

### Production inputs

Field health accepts either `spm` or `input_params.strokes_per_minute`.
Supply a positive finite speed. If both names appear on the same well,
their values must agree. A well's speed overrides either field default.
With neither speed supplied, field health uses 10 strokes/min.

Production uses positive operating hours supplied with the card, then
positive hours from the well test. With neither, the result reports
`assumed_24h`. Supplying only speed or tubing pressure in `input_params`
leaves the card runtime unset. A measured 24 hours retains its source.

For a 1.75 in pump, a 100 in stroke, 80% fillage and 12 operating hours,
6 strokes/min gives 85.680 barrels per day. The swept volume in cubic
inches is `π × (1.75 / 2)² × 100 × 0.80 × 6 × 60 × 12`. Divide by
9,702 cubic inches per barrel.

In legacy `WellTestData`, omit unmeasured `OilRate` and `WaterRate` fields.
With neither rate, `calculate_theoretical_production` uses the configured
pump efficiency. With either rate, it sums the supplied nonnegative rates
in barrels per day. Two measured zeros give 0% efficiency.

Ordinary dictionary and JSON dumps omit unset liquid and gas rates, water
cut, tubing pressure, context density and runtime. Reconstruction preserves
supplied zeros. For example, missing tubing pressure uses the 100 psi
assumption in the intake calculation. A measured 0 psi contributes zero.

## References

- API RP 11L: Recommended Practice for Design Calculations for Sucker Rod Pumping Systems
- API 11E: Specification for Pumping Units
- Gibbs, S.G.: "Predicting the Behavior of Sucker-Rod Pumping Systems" (JPT, 1963)

## Diagnostic round trip

The context solver uses the historical smoothed `downhole_card` for calculation
and classification by default. Workflow, field-health and configuration-driven
runs retain this filtered path. The Python solver constructor provides an
explicit `use_diagnostic_card=True` option for synthetic investigations:

- `downhole_card`: the historical smoothed card used for engineering calculations.
- `diagnostic_card`: unsmoothed strain load populated only when the option is
  enabled, used by `classify_with_context` and the diagnostic report plot.
  Both cards are serialized in `AnalysisResults`; the default diagnostic card
  is `None`. This option is not exposed through workflow configuration.

The classifier is trained on raw generated pump cards. Smoothing its input
removes oscillations and valve-closure detail used by that classifier. The
diagnostic load uses the same backward strain stencil at every cyclic sample:
`F[j] = E A (u[last,j] - u[last-1,j]) / dx`, from stress = modulus times strain
and stress = force / area: [OpenStax, University Physics vol. 1 (2016),
section 12.3, equations 12.34-12.36](https://openstax.org/books/university-physics-volume-1/pages/12-3-stress-strain-and-elastic-modulus).
The discrete basis is the forward boundary
in `card_generators.surface_card_from_pump_card` and the strain reconstruction
in `everitt_jennings.solver._full_load`. Substituting the forward boundary
`u[last-1] = u[last] - F dx/(EA)` gives `EA(F dx/(EA))/dx = F` independently
of the classifier. The final sample duplicates the first to close the cycle.
The historical calculation load retains its existing filtering and endpoint
stencil. Filter behavior is documented in the
[SciPy `savgol_filter` API, Parameters and Notes](https://docs.scipy.org/doc/scipy/reference/generated/scipy.signal.savgol_filter.html).

### Worked synthetic example

The following inputs are taken from
`examples/workflows/artificial-lift-field-health/input.yml`: rod diameter
1.0 in, rod length 5000.0 ft, pump diameter 1.75 in, pump depth 5000.0 ft and
speed 10.0 strokes/min. They define a synthetic test, not a field design basis.
Seed zero is a reproducibility input. Run with the source package on `PYTHONPATH`:

```python
from digitalmodel.marine_ops.artificial_lift.dynacard.card_generators import (
    ALL_GENERATORS, surface_card_from_pump_card,
)
from digitalmodel.marine_ops.artificial_lift.dynacard.diagnostics import PumpDiagnostics
from digitalmodel.marine_ops.artificial_lift.dynacard.everitt_jennings.adapter import (
    EverittJenningsContextSolver,
)
from digitalmodel.marine_ops.artificial_lift.dynacard.models import (
    DynacardAnalysisContext, PumpProperties, RodSection,
)

retained = 0
for mode, generate in ALL_GENERATORS.items():
    pump = generate(seed=0)
    ctx = DynacardAnalysisContext(
        api14="SYNTHETIC", surface_card=pump,
        rod_string=[RodSection(diameter=1.0, length=5000.0)],
        pump=PumpProperties(diameter=1.75, depth=5000.0), spm=10.0,
    )
    ctx.surface_card = surface_card_from_pump_card(pump, ctx)
    result = EverittJenningsContextSolver(ctx, use_diagnostic_card=True).solve()
    label = PumpDiagnostics().classify_with_context(result).classification
    retained += label == mode
    print(mode, label)
print(f"Labels retained: {retained}/{len(ALL_GENERATORS)}")
```

Answer: 18 of 20 supplied labels are recovered at this geometry and seed with
the option enabled. The current training policy excludes `TUBING_MOVEMENT`
and `PLUNGER_UNDERTRAVEL`: their default signatures do not distinguish them
from `NORMAL`. Both classify as `NORMAL` with diagnostic input. All 18 eligible
labels are retained; the excluded cases remain explicit prediction controls.
The default smoothed-card classification retains 14 of the 20 supplied labels.
Its six lost labels are `TUBING_MOVEMENT` (classified `PARAFFIN_RESTRICTION`),
`PLUNGER_UNDERTRAVEL` (`NORMAL`), `VALVE_LEAK_SV` (`NORMAL`),
`DELAYED_TV_CLOSURE` (`VALVE_LEAK_TV`), `SAND_ABRASION` (`BENT_BARREL`) and
`EXCESSIVE_VIBRATION` (`NORMAL`); a regression test pins these predictions.
These results use the stored 19-feature classifier, whose serialized model
version is `1.0`, with the current `SYNTHETIC_LABEL_EXCLUSIONS` policy. The earlier
16-of-20 filtered and 20-of-20 opt-in results used the previous training policy;
the 12-of-20 result in issue #1885 predates the retraining in issue #1884.
These are synthetic label-retention
counts; classifier field accuracy is **NOT_EVALUATED**. The worked example
and filtered-label regression are checked with NumPy 1.26.4 and SciPy 1.17.1;
the earlier prediction set also agreed with SciPy 1.11.4. The current prediction
set has not been checked with that older version.

This example uses a forward model that is the exact discrete inverse of the
solve: both use 200 spatial nodes, the same damping and the same fluid/tubing
defaults. Its retention counts do not establish performance with a different
grid, uncertain properties or measurement noise. In particular, recovery of
`ROD_PARTING` does not resolve the generator's disjoint load-range objection:
the classifier can distinguish a generator parameter rather than a physical
card property. Severity-ordering tests therefore check failure above warning
with controlled classifications, without qualifying that synthetic diagnosis.

With the option enabled at seeds zero, seven and forty-two, 53 of 60 supplied
labels are recovered; all 53 are eligible cases, giving 53 of 54 eligible.
The six excluded-label
cases classify as `NORMAL` and are not counted as recovered supplied labels.
The one eligible miss, `DELAYED_TV_CLOSURE` at seed forty-two, becomes
`VALVE_LEAK_TV` even when the raw generated card is merely closed, before any
solver is run. A strict expected-failure test preserves the desired supplied
label; another test verifies that the solver retains the equivalent closed-input
classification. Recalibrating that classifier/generator disagreement remains
unresolved. No alternative diagnosis is qualified by this example.

Classifier field accuracy is **NOT_EVALUATED**. Labelled real-card evidence is
still required under [the field-validation issue](https://github.com/vamseeachanta/digitalmodel/issues/1864).
Unsmoothing also preserves measurement noise; noise acceptance is
**NOT_EVALUATED**, and field reliability is not established. The diagnostic
path therefore remains opt-in. `classify_card(card)` classifies exactly the
card provided; callers selecting the diagnostic path use
`EverittJenningsContextSolver(ctx, use_diagnostic_card=True)` followed by
`classify_with_context`. Older stored results and comparison solvers without
a diagnostic card retain their explicit downhole-card path. Default report
disclosures retain their existing behavior and do not qualify field accuracy.
