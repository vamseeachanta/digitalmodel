# Passing-ship force knowledge pack

Engineering calculations (EC) · source revision `cc73875fe` · screening

## 1. Purpose and scope

Use this workflow to locate the largest sampled surge, sway and yaw loads on a
moored vessel during a parallel passage. Mooring line demand needs a separate response model.

## 2. Inputs and outputs

| Public symbol | Inputs and result | Source |
| --- | --- | --- |
| `router` | Vessels, water and stagger sweep to signed loads, peaks and two CSV paths | [src/digitalmodel/passing_ship_forces/workflow.py:L53-L120] |

Table 1. Public definitions and their implementation.

Supply `cfg["passing_ship_forces"]` to `digitalmodel.passing_ship_forces.router`.
For SI results, give each vessel's length (m) and midship area (m²), centreline
separation (m), speed (m/s), water density (kg/m³) and optional depth (m).
Supply both beams to check overlap. Use either stagger values in metres or a range.
Normalised ranges scale by moored length. The router replaces the input block
with loads (N and N·m), peak locations and CSV paths. Preserve the original input.

## 3. Method and governing sources

The method in [src/digitalmodel/hydrodynamics/wang_passing_ship.py:L1-L68]
cites Wang (1975), p. 247 and Varyani et al. (2003), equations (2.4)–(2.9).
It integrates parabolic area curves and sums bottom images for finite depth.
For depth h, the default takes ceil(64 D/h) image pairs per station. D is the
largest horizontal distance between the two hulls' centreline endpoints.
The omitted tail bound decreases with the fourth power of the vertical
cutoff distance, even when the net load crosses zero. The automatic limit
is 32,768 pairs. An explicit count bypasses this bound. Set `n_images` to
10 to reproduce the legacy comparison.
Positive stagger puts the passing vessel ahead. Positive sway means attraction.
The peak calculation retains the sign at the largest absolute sample.

## 4. Worked examples and regression examples

The synthetic SI case in `tests/docs/test_routed_pack_functions.py::test_passage_scaling`
uses two 100 m vessels of 80 m² midship area, 12 m beam, separation 40 m and
density 1025 kg/m³ in deep water. Doubling speed from 2 to 4 m/s multiplies
the abeam attraction by (4/2)² = 4. At 40 m the separation exceeds the sum of
half beams (12 m). Removing beam data leaves overlap undetermined.

## 5. QA gates and executable checks

Run `python -m pytest tests/docs/test_routed_pack_functions.py tests/hydrodynamics/test_passing_ship_forces_workflow.py tests/hydrodynamics/test_wang_passing_ship.py`.
Check geometry and stagger validation (G0), CSV values (G1), symmetry and speed
scaling (G2), then retain depth mode and the input grid with both files (G5).

## 6. Known failure modes and pitfalls

Omitting depth selects deep water. Supplying only one beam raises an error.
With neither beam, inspect `hull_overlap_check` in the returned block because
the summary CSV omits it. A coarse grid can miss the governing excursion.

## 7. Lessons log

A speed reversal alone leaves the squared speed unchanged. Reverse the order
of stagger samples when interpreting a passage in the opposite direction.

## 8. Ownership

The hydrodynamics maintainer owns the implementation. The berth engineer
selects the passing track and checks geometry, depth and operating limits.

## 9. Dependencies and implementation inventory

The NumPy sweep delegates to `wang_passing_forces`. The separate
`passing_ship` package has its own configuration and command line.

## 10. Coverage and open items

NOT_EVALUATED — full hull geometry, bank effects, time-dependent line tension,
fender reaction and berth-specific validation. A limiting transit speed is not established.
