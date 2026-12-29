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
  (comparison only) and a legacy time-domain finite-difference solver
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
comparison = workflow.compare_solvers()
print(comparison["comparison"])  # stroke_diff_pct, load_rmse_pct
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

### Fillage and motor sizing

Corner detection takes paired, nonempty vectors of finite real positions
and loads. A constant load cannot establish transfer. The detector scores
each downstroke sample by remaining travel minus remaining load, each
scaled by the full card span. The knee is the highest scoring point
after at least 35% of the available downstroke load drop. A turn of at
least 45° in those coordinates marks a sharp knee.

The final transfer step must exceed twice the largest absolute change
between adjacent samples remaining through the bottom of the stroke.
At least one later interval is required. The branch can slope. In the
synthetic taper, a 140 lbf drop followed by four 69 lbf drops qualifies
because 140 > 138. The corner advances to sample 16 and fillage is 20%.
With four 70 lbf drops, 140 = 2 × 70. The corner stays at sample 15 and
fillage is 25%. Sample indices start at zero.

A sharp knee can advance only one sample. At a rounded knee the detector
follows consecutive drops to the first qualifying step. If none qualifies,
an initial drop above 1% of the full load span can advance a rounded knee
by one sample.

These are sampling assumptions. Noise or unequal sample spacing can
place the corner differently. In the synthetic regression cases, the
50-inch and 20-inch effective strokes on a 100-inch card give 50% and
20% fillage. With a 1.75-inch bore, 6 strokes per minute and 24 hours of
operation, multiplying each effective stroke by the bore area and daily
strokes and dividing by 9,702 cubic inches per barrel gives 107.10 and
42.84 barrels per day.

The motor model and prime mover type are text. Empty strings mean
unspecified. For electric motors, an explicit NEMA design B or D takes
precedence over descriptive text and frame numbers, including when the
frame appears before the design. A direct designation such as `NEMA-D`
or `NEMA Type D` takes precedence over `NEMA Class B insulation` in
either order. Standalone `NEMA Class B` and `NEMA Class D` remain
legacy fallbacks. Descriptions such as `NEMA D oilfield
design` retain the stated letter. A lone `NEMA Design`, an incomplete
`Design Letter` or a code such as `Design D300` raises a validation error.
An electric motor with no designation defaults to B. The cyclic factor
sizes the motor. Average energy uses the unfactored power.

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
| `finite_difference.py` | Legacy time-domain finite difference solver (unqualified) |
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

### Finite Difference (legacy, unqualified)

Use `everitt_jennings` for reported values. The legacy solver has no
field parity record. It takes uniformly timed, paired finite positions
and loads. When both final measurements repeat the first pair, the solver
omits that pair from the time grid and smoothing filter, then closes
the output card. A distinct last measurement stays in the calculation.
The solver selects upstroke damping where centered surface travel is
positive and downstroke damping elsewhere. Each solve checks the unfiltered
load for excursions below −500 lbf. This is a screening assumption.
`FiniteDifferenceSolver` now defaults to `savgol_window=0` (previously 21).
Both a direct solve and the finite-difference result in `compare_solvers()`
use the unfiltered load by default. To smooth the returned load, set a
positive integer window above the nonnegative integer `savgol_polyorder`.
The filter wraps across the cycle boundary. Smoothing can change downstream
calculations but leaves the buckling verdict unchanged. Noise in the raw
measurements can trigger a warning.

The 24-sample synthetic card reaches −580.47 lbf at every starting phase,
with or without closure. The independent undamped solution gives −582.74 lbf.
For the 96-sample card with an eighth harmonic, the solver reaches
−620.72 lbf and the undamped solution gives −608.67 lbf. Even with a
21-sample filter, which raises the displayed minimum to −356.04 lbf,
the solver flags compression.

```python
workflow = DynacardWorkflow(ctx, solver_method="finite_difference")
```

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
of the classifier. The forward model closes each cycle with a copy of the first sample.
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
The default smoothed-card classification retains 15 of the 20 supplied labels.
It classifies `TUBING_MOVEMENT`, `PLUNGER_UNDERTRAVEL`, `VALVE_LEAK_SV` and
`EXCESSIVE_VIBRATION` as `NORMAL`, and `SAND_ABRASION` as `BENT_BARREL`.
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

With the option enabled at seeds zero, seven and forty-two, the round trip
retains all 54 eligible labels out of 60 supplied cases. The six excluded
cases classify as `NORMAL`. The forward model appends the first point when
the last point differs on either axis. This preserves the last measured
load even when the plunger has returned to its starting position.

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
