# Passing Ship Module — Sign Conventions & Unit System

## Coordinate System

All formulations use a coordinate system centered at the moored vessel midship. With +y to
starboard it is right-handed only with +z down:

```
+x (forward/bow)
    ^
    |
    |  Moored Vessel
    +--------->  +y (starboard)
    |
    |
    v  (port)
```

## Variable Mapping

| Concept | Python var | VBA var | Definition |
|---------|-----------|---------|------------|
| Moored ship position (integration) | `eta` | `x1` | [-L1/2, +L1/2] from midship |
| Passing ship position (integration) | `xi` | `x2` | [-L2/2, +L2/2] from midship |
| Stagger distance | `x` | `Xi` | Longitudinal offset: passing midship - moored midship |
| Lateral separation | `y` | `Eta` | Centerline-to-centerline transverse distance (always positive) |
| Moored vessel length | `L` (first arg) | `Length_M` | Length between perpendiculars |
| Passing vessel length | `L` (context) | `Length_P` | Length between perpendiculars |

## Stagger Sign Convention

- `x > 0` (Xi > 0): Passing ship midship is **ahead** of moored ship midship
- `x = 0`: Ships are **abeam** (midships aligned)
- `x < 0` (Xi < 0): Passing ship midship is **behind** moored ship midship

## Force Sign Convention

| Force/Moment | Positive Direction | Physical Meaning |
|-------------|-------------------|------------------|
| Surge (Fx) | Forward (+x) | Pulled toward bow |
| Sway (Fy) | Starboard (+y) | Pushed to starboard |
| Yaw (Mz) | Clockwise (bow-to-starboard) | Bow turns to starboard |

### Key Properties at Special Positions

| Position | Surge | Sway | Yaw |
|----------|-------|------|-----|
| ξ = 0 (abeam) | ≈ 0 (antisymmetric) | Maximum (suction peak) | ≈ 0 (antisymmetric) |
| ξ = +L/4 | Non-zero | Decreasing | Non-zero |
| ξ → ∞ | → 0 | → 0 | → 0 |

## Kernel Functions

| Python | VBA | Role | Physics |
|--------|-----|------|---------|
| `f_kernel` | `funcF` / `funcFInt` | Velocity potential interaction | Used for sway force and yaw moment |
| `g_kernel` | `funcG` / `funcGInt` | Stream function interaction | Used for surge force |

## Sectional Area Functions

Both implementations use a parabolic distribution:
- `S(x) = A_max × (1 - 4x²/L²)` — maximum at midship, zero at ends
- Python `s1_function` returns **dimensionless** [0,1]; multiplied by area externally
- VBA `SecArea1` returns **dimensional** (includes area factor)

## Force Scaling Differences

| Force | Python coefficient | VBA coefficient | Note |
|-------|-------------------|-----------------|------|
| Surge | `(2/3)·ρU²·A1·A2·∬ g_kernel` | `ρU² / (2π)` | Different scaling — verify in benchmarks |
| Sway | `(2/3)·ρU²·A1·A2·∬ f_kernel` | `ρU²η / π` | VBA multiplies by η outside integral |
| Yaw | `(2/3)·ρU²·A1·A2·∬ η·f_kernel` | `ρU²η / π` | Python puts the moment arm η inside the integral |

The Python column is what `formulations.py` computes
(`calculate_surge_force_infinite`, `calculate_sway_force_infinite`,
`calculate_yaw_moment_infinite`); A1 and A2 are the midship section areas of
the moored and passing ships. The 2/3 prefactor carries no citation in the
code.

**These scaling differences are the primary source of potential numerical mismatches** and must be verified in Phase 1d benchmarks.

## Unit System

| Quantity | Calculator (SI) | MathCAD Reference | Conversion |
|----------|----------------|-------------------|------------|
| Length | m | ft | × 0.3048 |
| Area | m² | ft² | × 0.09290 |
| Velocity | m/s | ft/s | × 0.3048 |
| Density | kg/m³ | slug/ft³ | × 515.379 |
| Force | N | lbf | × 4.44822 |
| Moment | N·m | lbf·ft | × 1.35582 |

### Unit Strategy

- **Calculator API**: Always SI (m, kg/m³, N)
- **Benchmark reference data**: Imperial (as published in Wang paper / MathCAD)
- **Tests**: Convert Imperial reference → SI before calling calculator, convert results back for comparison
- **PassingShipSpec schema**: SI (user-facing)

## OrcaFlex / AQWA Coordinate Mapping (Phase 3)

| This Module | OrcaFlex | AQWA | Notes |
|-------------|----------|------|-------|
| +x (fwd) | +x (fwd) | +x (fwd) | Aligned |
| +y (stbd) | +y (port) | +y (port) | **Both flipped** |
| +z (down) | +z (up) | +z (up) | **Both flipped** |
| +yaw (bow to stbd) | +Rz (bow to port) | +Rz (bow to port) | **Both flipped** |

Both programs use right-handed vessel axes with +z up (Orcina OrcaFlex help, Coordinate
systems; Ansys AQWA help, Axes Systems). The two frames differ by a 180° rotation about x,
so Fy and Mz change sign and Fx does not. `to_aqwa_format` and `to_orcaflex_format` apply
this change; values from the calculator itself stay in this module's axes.

## Quasi-static response

The response API uses the same surge, sway and bow-to-starboard yaw signs.
Motions are metres and radians; line and fender histories are N. Existing schema
pretensions in kN are converted once at the response boundary. Wind direction
is a body-relative meteorological **from** direction, clockwise from the bow.
The caller must transform global bearings first. The model solves independent
static equilibria; timestamps do not imply dynamic time integration.

See [response method and worked example](../../../../docs/domains/hydrodynamics/passing-ship-response.md)
for required stiffnesses, validity bounds, equations, sources and limitations.
