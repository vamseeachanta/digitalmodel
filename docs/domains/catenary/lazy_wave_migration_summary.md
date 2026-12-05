# Lazy-Wave Catenary Solver - Migration Summary

> **Revised 2026-12-05 (correction).** This summary was updated to match the code after PR #4288. Superseded statements: the hang-off vertical force was given as `Fv = Fh + w * S_hangoff`, which exceeded equilibrium by one horizontal-force component; the coverage was given as 100 % (statement coverage is 114 of 124, 91.9 %); 2 of 4 legacy comparison tests were reported as failing (all 4 pass); the import paths and line numbers had moved; and the port was described as production-ready without a stated criterion. The earlier text is kept in the repository history.

## Overview

`lazyWaveCatenaryEquation` and the typed `LazyWaveSolver` both calculate the hang-off vertical force from the submerged weight of the hang-off-to-sag segment.

## Implementation Details

### Files Created

1. **lazy_wave.py**
   - Five catenary segments are solved from hang-off to touchdown.
   - The unit suite exercises 114 of 124 executable statements.
   - The hang-off force components are compared with the current legacy implementation.

2. **test_lazy_wave_catenary.py**
   - All 15 unit tests pass.
   - Validates segment calculations, forces, and geometry

3. **test_lazy_wave_legacy_comparison.py**
   - Direct comparison with legacy implementation
   - Both force components agree within a relative tolerance of 1e-9 for the comparison fixture.
   - All 4 comparison tests pass.

### Mathematical Formulas Ported

The following relations describe the five segments for a positive bare-riser submerged weight and a negative net weight in the buoyed section.

#### Hang-off Section (equivalent geometry in catenary_equation.py, lines 74–78)
```python
tanq = tan(90° - q)
BendRadius = d * cos(90° - q) / (1 - cos(90° - q))
S = BendRadius * tanq
X = BendRadius * asinh(tanq)
```

#### Sag-to-Buoyancy Section (catenaryMethods.py, lines 85–97)
```python
BendRadius = initial_bend_radius
d = (hog_elev - sag_elev) * |w_buoy| / (|w_buoy| + |w|)
X = BendRadius * acosh(d/BendRadius + 1)
S = BendRadius * sinh(X/BendRadius)
```

#### Buoyancy-to-Hog Section (lines 99–115)
```python
BendRadius = initial_bend_radius * w / |w_buoy|
d = (hog_elev - sag_elev) * |w| / (|w_buoy| + |w|)
X = BendRadius * acosh(d/BendRadius + 1)
S = BendRadius * sinh(X/BendRadius)
```

#### Hog-to-Buoyancy Section (lines 117–128)
```python
BendRadius = (same as buoyancy-to-hog)
d = hog_elev * |w| / (|w_buoy| + |w|)
X = BendRadius * acosh(d/BendRadius + 1)
S = BendRadius * sinh(X/BendRadius)
```

#### Buoyancy-to-Touchdown Section (lines 130–142)
```python
BendRadius = initial_bend_radius
d = hog_elev * |w_buoy| / (|w_buoy| + |w|)
X = BendRadius * acosh(d/BendRadius + 1)
S = BendRadius * sinh(X/BendRadius)
```

#### Force Calculations

The force components are calculated in `lazyWaveCatenaryEquation` (`catenaryMethods.py`, lines 155–156) and `LazyWaveSolver.solve` (`lazy_wave.py`, lines 359–360).

```python
Fh = BendRadius * w
Fv = w * S_hangoff
```

Here `w` is the bare riser's submerged weight per unit length (N/m), `BendRadius` is the radius derived from the hang-off span and departure angle (m), and `S_hangoff` is the arc length from hang-off to the sag bend (m). Before PR #4288, the legacy expression was `Fv = Fh + w * S_hangoff`, which exceeded vertical equilibrium by one horizontal-force component.

## Test Results

### Unit Tests (test_lazy_wave_catenary.py)
```
15 of 15 unit tests passed
114 of 124 executable statements covered in lazy_wave.py (91.9%)
```

Tests verify:
- ✅ Hang-off section calculation
- ✅ Sag-to-buoyancy segment
- ✅ Buoyancy-to-hog segment
- ✅ Hog-to-buoyancy segment
- ✅ Buoyancy-to-touchdown segment
- ✅ Force calculations (Fh, Fv)
- ✅ Summary totals
- ✅ Legacy dict conversion
- ✅ Segment count
- ✅ Negative buoyancy weight handling
- ✅ Different weight ratios
- ✅ Edge cases (small angle, large angle, and hog/sag elevations of 201 m and 200 m, separated by 1 m)

### Legacy Comparison Tests
```
4 of 4 comparison tests passed
```

For the 15° comparison fixture, the following quantities agree within a relative tolerance of 1e-9.

- Hang-off radius, arc length and horizontal distance.
- Vertical spans, arc lengths and horizontal distances of the four remaining segments.
- Horizontal and vertical forces from the full solution, and the grouped arc lengths and horizontal distances.
- Both force components in the converted legacy summary.

## Usage Examples

### Modern API

```python
from digitalmodel.marine_ops.marine_analysis.catenary import LazyWaveSolver, LazyWaveConfiguration

# Configure lazy-wave riser
config = LazyWaveConfiguration(
    hangoff_angle=15.0,              # degrees
    hangoff_below_msl=50.0,          # m
    hog_bend_above_seabed=300.0,     # m
    sag_bend_elevation=150.0,        # m
    weight_without_buoyancy=1000.0,  # N/m (bare riser)
    weight_with_buoyancy=-500.0,     # N/m (with buoyancy modules)
    vertical_distance=500.0,         # m from hang-off to seabed
)

# Solve
solver = LazyWaveSolver()
results = solver.solve(config)

# Access results
print(f"Horizontal force: {results.horizontal_force:.0f} N")
print(f"Vertical force: {results.vertical_force:.0f} N")
print(f"Total arc length: {results.total_arc_length:.1f} m")
print(f"Total horizontal distance: {results.total_horizontal_distance:.1f} m")

# Access individual segments
for segment in results.segments:
    print(f"Segment: S={segment.arc_length:.1f}m, X={segment.horizontal_distance:.1f}m")
```

The 500 m hang-off-to-seabed span and 150 m sag elevation give a 350 m hang-off-to-sag drop. At 15° from vertical, the derived radius is 122.219 m. The earlier example supplied a 2,000 m radius, which the current configuration rejects as inconsistent with that geometry.

| Quantity | Result for the example |
| --- | ---: |
| Hang-off-to-sag arc length (m) | 456.129 |
| Horizontal force (N) | 122,219 |
| Vertical force (N) | 456,129 |
| Total arc length (m) | 1,376.9 |
| Total horizontal distance (m) | 1,010.9 |

Table 1. Results are calculated with the derived radius. Applied to the same geometry, the historical legacy expression gives a vertical force of 578,348 N, an excess of 122,219 N.

### Legacy Compatibility

```python
# Convert to legacy dict format
legacy_dict = solver.to_legacy_dict(results, config)

# The current legacy and converted results share these summary fields.
print(legacy_dict['Summary']['Fh'])
print(legacy_dict['Summary']['Fv'])
print(legacy_dict['Summary']['HangOffToBuoyancy']['S'])
```

## API Documentation

### LazyWaveConfiguration

Input parameters for lazy-wave analysis:

- `hangoff_angle`: Departure angle from vertical at the vessel [degrees]
- `hangoff_below_msl`: Hang-off depth below mean sea level [m]
- `hog_bend_above_seabed`: Hog bend elevation above seabed [m]
- `sag_bend_elevation`: Sag bend elevation above seabed [m]
- `weight_without_buoyancy`: Bare riser weight per length [N/m]
- `weight_with_buoyancy`: Net submerged weight per unit length in the buoyed section [N/m], required to be negative
- `vertical_distance`: Vertical span from hang-off to seabed [m]
- `hangoff_bend_radius`: Optional cross-check against the radius derived from span and angle [m]

### LazyWaveResults

Output from lazy-wave analysis:

- `hangoff_to_sag`: Hang-off to sag bend section
- `sag_to_buoyancy`: Sag bend to buoyancy start
- `buoyancy_to_hog`: Buoyancy start to hog bend
- `hog_to_buoyancy_end`: Hog bend to buoyancy end
- `buoyancy_to_touchdown`: Buoyancy end to touchdown
- `total_arc_length`: Total arc length [m]
- `total_horizontal_distance`: Total horizontal distance [m]
- `horizontal_force`: Horizontal force Fh [N]
- `vertical_force`: Vertical force at hang-off Fv [N]
- `segments`: List of all segments for plotting
- `summary`: Grouped geometry and force components under the legacy keys, with additional tension and closure entries

### LazyWaveSegment

Individual segment properties:

- `arc_length`: Arc length S [m]
- `horizontal_distance`: Horizontal projection X [m]
- `vertical_distance`: Vertical span d [m]
- `bend_radius`: Catenary bend radius [m]
- `weight_per_length`: Effective weight per length [N/m]

## Integration with Unified Module

The lazy-wave solver is now exposed through the unified catenary module:

```python
from digitalmodel.marine_ops.marine_analysis.catenary import (
    # Standard catenary (Phase 1)
    CatenarySolver,
    CatenaryInput,
    CatenaryResults,

    # Lazy-wave (Phase 2)
    LazyWaveSolver,
    LazyWaveConfiguration,
    LazyWaveResults,
    LazyWaveSegment,

    # Legacy compatibility
    catenaryEquation,
    catenaryForces
)
```

## Numerical Accuracy

The independent signed-weight check is `test_slwr_equilibrium_and_recorded_legacy_force_divergence` in `tests/subsea/catenary_riser/test_static_reconciliation.py`: the vertical reaction is compared with the signed weight sum of all five segments calculated independently of the solver. The unit force test in `tests/test_lazy_wave_catenary.py` uses the returned hang-off arc length and does not independently establish that geometry.

For the shallow and deep lazy-wave reconciliation cases, the OO vertical force agrees with the independently calculated net submerged weight of the suspended riser within a relative tolerance of 1e-12. The legacy vertical force agrees with the independent vertical reaction to the same tolerance. Each OO segment's arc length, horizontal distance and vertical span agree with the independent geometry within a relative tolerance of 1e-9.

## Legacy vs Modern Comparison

| Aspect | Legacy | Modern |
|--------|--------|--------|
| Type Safety | ❌ Dict-based | ✅ Dataclasses |
| Documentation | ❌ Minimal | ✅ Comprehensive |
| Testing | 4 direct comparison tests | 15 unit tests |
| Error Handling | X-only input raises `NotImplementedError` | An inconsistent radius raises `LazyWaveConfigurationError` |
| Code Organization | ❌ Monolithic | ✅ Modular |
| Hang-off vertical force | `w * S_hangoff` | Agrees with legacy within 1e-9 relative tolerance for the comparison fixture |

## Known Issues

### Legacy X-only Input

In `catenaryEquation` (`catenaryMethods.py`, lines 41–49), the angle-driven branch is evaluated before the unsupported X-only branch.
```python
elif data.get("X") is not None:
    raise NotImplementedError("Not implemented yet")
```

The comparison fixture supplies a departure angle, so the angle-driven calculation is used even when the input dictionary already contains a computed X.

## Future Enhancements

Potential improvements for future development:

1. **Plotting Support**: Add lazy-wave profile plotting (similar to legacy `lazyWavePlot`)
2. **Optimization**: Add automatic buoyancy module placement optimization
3. **Dynamic Analysis**: Extend to time-domain dynamic analysis
4. **Fatigue Analysis**: Integrate with fatigue damage modules
5. **Multi-Riser**: Support for multiple risers in lazy-wave configuration

## References

### Legacy Implementation
- Module: `digitalmodel.subsea.catenary_riser.legacy.catenaryMethods`
- Functions: `sagHogEquation` (lines 79–144), `lazyWaveCatenaryEquation` (lines 147–185)
- Original author: Digital Model Project

### Modern Implementation
- Module: `digitalmodel.marine_ops.marine_analysis.catenary.lazy_wave`
- Tests: `test_lazy_wave_catenary.py`, `test_lazy_wave_legacy_comparison.py`, `test_lazy_wave_force_equilibrium.py`, `test_static_reconciliation.py`
- Documentation: Comprehensive docstrings and type hints

## Conclusion

For the documented example, both the typed result and the legacy summary give a hang-off vertical force of 456,129 N. For physically valid lazy-wave runs with the same geometry and signed weights, historical legacy results calculated before PR #4288 exceed the current equilibrium value by their corresponding horizontal force.

Historical cases with a net-heavy buoyed section require reassessment. The historical solver used the absolute buoyed weight and accepted positive values such as +500 N/m; the current solver requires a finite negative net submerged weight and rejects that input. Subtracting the horizontal force from such a historical result does not establish a valid lazy-wave solution.
