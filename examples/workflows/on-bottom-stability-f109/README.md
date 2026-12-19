# On-Bottom Stability F109 Workflow

Computes DNV-RP-F109 lateral stability for a concrete-coated Gulf of Mexico pipeline using bundled pipe, soil, and metocean inputs.

The input states `safety_factor` explicitly and `metocean.load_basis: peak_amplitudes`: the velocity and acceleration are extreme-cycle amplitudes, so drag plus inertia bounds the peak horizontal load. An `instantaneous` sample reports utilisations without stability verdicts.

Run:

```bash
uv run python -m digitalmodel examples/workflows/on-bottom-stability-f109/input.yml
```

Expected output:

- `examples/workflows/on-bottom-stability-f109/results/input.yml`
