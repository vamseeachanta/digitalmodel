# Hydrodynamics and Wave Mechanics — Method Selection

> WRK-5067 (issue #207). Basis: `hydrodynamics-literature.md` (R-numbers refer to its reference table).

## 1. Primary method per sub-domain

| Sub-domain | Primary method | Rationale | Repository module |
|------------|----------------|-----------|-------------------|
| Wave spectra | JONSWAP (γ = 3.3 default), PM for fully developed seas | Two-parameter input (Hs, Tp); DNV-RP-C205 Sec. 3.5 | `hydrodynamics/wave_spectra.py` |
| Wave kinematics | Airy with Wheeler stretching; Ursell number flags steep or shallow cases | Fast; limits are checkable | `wind_energy/waves.py` |
| Slender-member loads | Morison, D/λ < 0.2 | Closed form, needs only C_D and C_M | `wind_energy/waves.py` (`morison_pile_load`) |
| Large-volume loads | Panel diffraction/radiation | D/λ ≥ 0.2 | `hydrodynamics/diffraction/` |
| RAO and responses | Linear spectral analysis, S_R = \|H\|² S | Gaussian, narrow-band statistics | `hydrodynamics/seakeeping.py` |
| Hull resistance | Holtrop-Mennen with ITTC-78 practice for model data | Regression suited to screening | `naval_architecture/holtrop_mennen.py` |

Table 1. Primary method per sub-domain.

## 2. Morison versus diffraction

| Criterion | Morison | Diffraction |
|-----------|---------|-------------|
| D/λ | < 0.2 | ≥ 0.2 |
| Dominant physics | Drag and inertia | Scattering and radiation |
| Inputs | C_D, C_M, kinematics | Mesh, RAO database |
| Cost | Milliseconds | Minutes to hours |

Table 2. Regime selection (R1, R3).

For a pile with D = 2.0 m and T = 10 s, λ ≈ 151 m at h = 50 m, so D/λ = 0.013 and Morison applies.

## 3. Wave theory selection

| Condition | Theory |
|-----------|--------|
| Low steepness, Ursell number small | Airy |
| Steep, intermediate to deep water | Stokes (higher order) |
| High waves, shallow water, large Ursell number | Stream function or cnoidal |

Table 3. Wave theory selection (R3, R8, R16).

Only Airy is implemented. `morison_pile_load` returns the Ursell number; a large value means that the result is outside the linear-theory range and is not established.

## 4. Spectral model selection

JONSWAP is selected for North Sea-type, fetch-limited seas; PM for fully developed seas with no peak enhancement. Bimodal (swell plus wind sea) conditions are not represented by either model and need a combined spectrum.

## 5. Worked examples (pinned in tests)

Hs = 4 m, Tp = 10 s; input values and results below are asserted in `tests/hydrodynamics/test_wave_mechanics_study_examples.py`.

| Example | Result |
|---------|--------|
| JONSWAP, γ = 3.3: m0 | 1.000 m² (Hs = 4√m0 = 4.000 m) |
| JONSWAP: m2 | 0.6507 m²/s² |
| Deep-water k at T = 10 s | 0.04026 1/m (ω²/g) |
| Design wave Hmax at h = 100 m | 7.44 m (1.86 Hs, below the 0.78h limit of 78 m) |
| Morison pile, H = 6 m, T = 10 s, h = 50 m, D = 2 m, C_D = 1.0, C_M = 2.0 | Peak base shear 184.4 kN; peak mudline moment 5855.7 kN·m (each at its own phase) |
| Heave-type RAO (ωn = 0.6 rad/s, ζ = 0.1) × JONSWAP | m0 = 10.29; significant amplitude 6.416; P(X > 2.0) = 0.823 |
| Holtrop-Mennen, 121.92 m hull, 7.72 m/s | R_T = 195.7 kN |

Table 4. Worked examples. The Morison inertia-only amplitude is 183.6 kN, so the load is inertia dominated (KC is low). The RAO example uses a synthetic single-degree-of-freedom transfer function, which is not a vessel RAO. The Holtrop-Mennen value is calculated with the 1982 formulas, which reproduce the published example; agreement with measured resistance is not established.

## 6. Status against issue #207

- Literature (≥ 12 references) and method selection: documented here.
- Validated modules and ≥ 10 tests: 13 tests added, using existing modules.
- Not done: plots, and archival of child WRKs (tracked outside this repository).
