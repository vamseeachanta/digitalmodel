# Capytaine cylinder benchmark: offline evaluation of recorded arrays

`digitalmodel.hydrodynamics.capytaine.cylinder_benchmark` scores supplied added-mass and damping arrays against the case 2.1 reference without starting or importing any solver. `cylinder_benchmark_report.write_cylinder_report` writes the result as `result.json` and a self-contained `report.html` with three overlays (A11, A33, B33) and the metric table.

## Reference

`load_cylinder_reference` reads `docs/domains/orcawave/L00_validation_wamit/2.1/benchmark/hydro_data.yml` and selects the `OrcaWave (.owd)` source by name; a missing source raises rather than falling back to the `OrcaWave (spec.yml)` entry. The reference is an OrcaWave solve of the WAMIT validation geometry, not an independent WAMIT result. Added mass (te) and damping (kN.s/m) are multiplied by 1000 to SI, which is the repository convention of the native cylinder test. The file's SHA-256 travels with the result.

## Criteria (`capytaine-cylinder-2.1-screening-v1`)

A11 and A33 correlation r > 0.95, A33 relative error < 0.20 at 0.5 rad/s, and B33 correlation r > 0.90, all strict. These are the repository screening tolerances of `tests/hydrodynamics/capytaine/test_cylinder_benchmark.py`; they establish no classification-society compliance.

## Input contract

A computed record is a mapping with `omegas` (rad/s, finite, positive, strictly increasing), `added_mass` and `damping` arrays of shape (n, 6, 6) in SI, `units: "SI"`, `dof_order` Surge to Yaw, `case` with `radius_m`, `draft_m`, `rho_kg_m3`, `water_depth_m` and `origin_m`, and `kind` (`synthetic` or `native`). Correlations interpolate the reference only inside its frequency range; 0.5 rad/s has to be on both grids.

## Limits

The overall result is PASS only when both records carry complete, matching case metadata and all four metrics pass. The checked-in reference records no radius, draft, density, depth convention or origin, so a comparison against it is NOT_EVALUATED until that metadata is established from the case definition; this is an open qualification gap, not a solver result. Only A33 has a magnitude check. Native Capytaine runs, the two-mesh convergence check and the OC4 comparison remain open on issue 465.
