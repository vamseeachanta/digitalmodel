# Laminar flat-plate — Blasius verification case

Reference OpenFOAM case backing the verification report
[`../../flat-plate-blasius-verification.html`](../../flat-plate-blasius-verification.html)
(digitalmodel issue #1192, epic #1161).

This is a **known-answer verification**: a sharp-leading-edge laminar boundary layer whose
skin friction and velocity profiles have an exact analytical answer (Blasius, 1908).

## Result

| Metric | Result |
|--------|--------|
| Skin friction `Cf(Re_x)` vs `0.664/√Re_x` | mean 4.6%, max 5.2% (developed region) |
| Velocity profile collapse onto `f'(η)` | RMS(u/U∞) = 0.025 over 0 ≤ η ≤ 6 |
| Mesh | 28,600 cells, `checkMesh` OK |
| Solver in archived run | OpenFOAM ESI v2312 `simpleFoam`, laminar |

## Conditions

`U∞ = 1 m/s`, `ν = 1e-5 m²/s`, plate length `L = 0.1 m` → `Re_L = 1e4` (laminar; `Re_x < 5e5`).

## Key modelling decision

A naive setup (plate starting at the velocity inlet) over-predicts `Cf` by ~30% because the
sharp no-slip leading edge sits in the inlet, creating a spurious singularity and a too-thin
boundary layer. The fix — and the dominant error source found in the verification — is a **20 mm
shear-free (`symmetryPlane`) run-in** ahead of the plate, so the stream arrives uniformly and the
boundary layer develops from a true `x = 0` origin. See the report's solution-verification table.

## Reproduce

Run `uv run openfoam doctor` on the solver host.

```bash
source scripts/cfd/lib/cfd_chain.sh
cfd_load_openfoam
cd <a writable copy of this case>
blockMesh
simpleFoam                 # ~30 s; velocity residual → ~4e-6 (steady)

# post-process + compare to Blasius (writes results.json + 2 PNGs):
uv run python analyze_flat_plate.py . ./validation_results
```

The `wallShearStress` function object (in `system/controlDict`) writes the wall traction used
for `Cf`; the analysis script reconstructs the Blasius solution by shooting the Blasius ODE.

## Station data, builder case (#1167)

`v2606_builder_stations.csv` holds the 187 developed stations (1500 ≤ Re_x ≤ 1e4)
of the builder case (`build_flat_plate_case`, 800 iterations) solved with
OpenFOAM v2606, as returned by `extract_plate_blasius_errors`. Columns: x (m),
Re_x on the inlet U, U_e/U, then signed relative errors of Cf and delta99 against
Blasius on U (the #1167 gate) and on the local edge velocity U_e (diagnostic).
On U: Cf mean 4.653%, max 5.189%, 83 stations above 5%; delta99 mean 3.793%,
max 4.260%. On U_e: Cf max 1.450%, delta99 max 3.094%. U_e/U is 1.0243 to 1.0270.
The #1167 gate on U is not met; Cf exceeds 5% at 83 stations.
