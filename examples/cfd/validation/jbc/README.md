# JBC calm-water resistance validation (OpenFOAM v2606)

This directory holds the scripted validation of the hull-resistance CFD set-up against the public Japan Bulk Carrier (JBC) benchmark, Tokyo 2015 CFD Workshop case 1.1a:

- bare hull with no energy-saving duct, rudder or propeller;
- model scale, Lpp 7.0 m, Fr 0.142, Re 7.46 × 10⁶;
- calm water, towed.

Results and the engineering report are in [docs/domains/cfd/benchmarks/jbc](../../../../docs/domains/cfd/benchmarks/jbc/README.md).

| File | Purpose |
|---|---|
| `Allrun` | End to end. It downloads the geometry, builds the STL, writes one case per grid, runs each grid through `scripts/cfd/rerun_case.sh` and post-processes the results. |
| `jbc_geometry.py` | Converts the NMRI IGES to a closed STL. It caps the deck, scales the hull and sets the sinkage and trim. It checks that the surface is watertight and compares the volume and wetted area with the published values. |
| `jbc_case.py` | Writes the OpenFOAM case for one grid (coarse, medium or fine). All mesh rules sit in `MESH_RULES`, in units of Lpp. |
| `jbc_post.py` | Computes C_T, C_F and C_P, the iterative uncertainty, and the attitude-equilibrium check. It runs the grid study (Roache GCI and the ITTC factor-of-safety method), writes the summary CSV and draws the plots. |
| `functions.txt` | Wave probes, the free-surface iso-surface and the hull patch, recorded at the final time. |

## Running

```sh
# 16 ranks, coarse and medium; then the fine grid, warm-started from the medium result
examples/cfd/validation/jbc/Allrun /path/to/work coarse medium
examples/cfd/validation/jbc/Allrun /path/to/work fine
```

Requirements:

- OpenFOAM v2606. `rerun_case.sh` refuses to run under any other version.
- `zstd`.
- Python with `cadquery-ocp` and `numpy` for the geometry step, and `numpy` and `matplotlib` for post-processing. Both are dependencies of this repository.

The geometry is downloaded at run time and is not redistributed: the NMRI page states no reuse terms. Run files stay in the work directory. Only the summary CSV and the plots are committed.

## Set-up

The set-up is derived from the v2606 `multiphase/interFoam/RAS/DTCHull` tutorial. It uses:

- LTS (`localEuler`, maxCo 10), k-ω SST and MULES VoF with vanLeer;
- a half domain with a symmetry plane;
- a fixed attitude at the measured sinkage and trim;
- smooth-wall `nutkWallFunction`, where the tutorial uses a rough wall.

| Rule (`MESH_RULES`) | Value | Note |
|---|---|---|
| Domain | x -2.0 to 2.5 Lpp, y -1.2 to 0, z -1.0 to 0.5 Lpp | AP at x = 0, inflow at +x |
| Background cell h0 | 0.07 Lpp (medium); coarse and fine at h0 × √2 and h0 / √2 | every size scales with h0 |
| Refinement boxes | 4 nested boxes, each halving x and y; the last box sets the hull zone at h0/16 and a wider free-surface box | horizontal refinement only, as in the tutorial |
| Free-surface band | z -0.005 to 0.007 Lpp at Δz = h0/80 | |
| Hull surface | snappyHexMesh level 1 on top of the hull zone (cell size h0/32); deck at level 0 | |
| Prism layers | first layer 2.83 mm on every grid (wall-function y+ ≈ 60 at the first-cell centre, ITTC-57 friction); expansion 1.3; the number of layers is chosen so the last layer is about half the hull cell | constant near-wall spacing across the grid family, per ITTC 7.5-03-01-01 |

| Wave damping | vertical-velocity sink (coded `vectorCodedSource`) for x < -1.0 Lpp, x > 1.75 Lpp and y < -0.8 Lpp; quadratic ramp to λ = 30 U/Lpp at the boundary | v2606 has no `verticalDamping` fvOption. Without it the LTS run sloshed at domain scale: probes off the hull swung 13 to 18 mm and C_T half-range was 25 to 50 % |

Table 1. Mesh rules.

To apply the rules to another hull:

1. Write its STL with `jbc_geometry.py --igs ... --lpp-m ... --draft-m ... --x-ap-src ...`.
2. Set `CONDITION` in `jbc_case.py`: Lpp, U, ρ, ν and the wetted area S0.
3. Keep `MESH_RULES` as it is.

The y+ target sets the first layer thickness from the Reynolds number. The free-surface resolution is reported as cells per Kelvin wavelength, 2π Fr² Lpp.
