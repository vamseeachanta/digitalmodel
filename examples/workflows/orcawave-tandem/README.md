# OrcaWave tandem multibody template (issue #942)

Two independent unit boxes, `UnitBoxLead` at x = 0 m and `UnitBoxTrail` at
x = 3 m, one behind the other along the global x axis. Neither body is
connected to the other (no `connection_parent`), and both use `symmetry: none`.

## Tandem versus side-by-side

- Tandem: bodies are separated along x (the usual heading-aligned
  arrangement, for example a shuttle tanker astern of an FPSO). This template.
- Side-by-side: bodies are separated along y. Not covered here; change the
  second body's `position` to a y offset to prepare one.

## What this example does

`python -m digitalmodel input.yml` validates `spec.yml` and converts it to an
OrcaWave model with `SpecConverter`. `dry_run: true` keeps it offline: no
OrcaWave licence is used and no native solve is launched.

## Limits

- Both meshes are byte copies of
  `examples/hydrodynamics/diffraction/unit_box_rao/unit_box.gdf`.
- Mass, centre of gravity and radii of gyration are synthetic demonstration
  values copied from the mean-drift template. They are not a design basis.
- The 3 m spacing only keeps the 1 m boxes apart. Hydrodynamic interaction
  results from this spec are not qualified.
- `readiness: ready` in the use-case registry means the spec prepares offline.
  It does not mean a native solve has been run or checked.

Generated with Claude Code
