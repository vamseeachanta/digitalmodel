# Load-offset curves of a spread mooring

Holds a vessel on four chain legs at a grid of offsets and tabulates the mooring loads in each direction. Use it to get mooring stiffness, to set a watch circle, and as a quick check of line sizing.

| Offset (m) | 0 deg: restoring force (kN) | Highest tension (kN) | 45 deg, along a leg: restoring force (kN) | Highest tension (kN) |
|---|---|---|---|---|
| 0 | 0 | 495 | 0 | 495 |
| 10 | 215 | 579 | 219 | 623 |
| 20 | 459 | 699 | 493 | 833 |
| 30 | 771 | 875 | 910 | 1202 |
| 40 | 1210 | 1143 | 1643 | 1898 |

These come from elastic catenaries, not OrcaFlex. The full tables are in `curves/`, one file per direction. The stiffness at zero offset is about 21 kN/m in each direction.

## Run it

```bash
# Catenary curves, no licence
python -m digitalmodel.solvers.orcaflex.load_offset spec.yml \
    --directions 0 45 90 --offsets 0 5 10 15 20 25 30 35 40 --output curves

# The same grid in OrcaFlex, on a licensed machine
python -m digitalmodel.solvers.orcaflex.modular_generator generate --input spec.yml --output model
python -m digitalmodel.solvers.orcaflex.load_offset model/master.yml --engine orcaflex \
    --vessel FPSO --directions 0 45 90 --offsets 0 5 10 15 20 25 30 35 40 --output curves-orcaflex
```

`write_case_models` writes the same grid as one OrcaFlex file per position, for a batch run.

## Reading the tables

- `restoring_force_kn` is positive when the mooring pulls the vessel back along the offset.
- The yaw moment is about the vessel origin at its offset position.
- A position whose statics fail stays in the table as `failed`, with the reason, and the command then returns 1.

## Licensed check to run

Run the second command block and compare with `curves/`. Differences should be small. The catenary has no seabed friction and OrcaFlex does, which changes the stretch of the chain on the seabed. No licensed run has been made.
