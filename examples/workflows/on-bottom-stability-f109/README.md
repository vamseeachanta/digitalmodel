# On-Bottom Stability F109 Workflow

Computes DNV-RP-F109 lateral stability for a concrete-coated Gulf of Mexico pipeline using bundled pipe, soil, and metocean inputs.

The input states `safety_factor: 1.41`, DNV-RP-F109 (October 2010) Table 3-6 for winter storms in the Gulf of Mexico, sand and rock, normal safety class. With it the pipe is **not** laterally stable: it needs 2,725 N/m submerged weight and has 2,134 N/m (utilisation 1.28). The former 1.1 is in no F109 table and gave 0.996.

The input also states `metocean.load_basis: peak_amplitudes`: the velocity and acceleration are extreme-cycle amplitudes, so drag plus inertia bounds the peak horizontal load. An `instantaneous` sample reports utilisations without stability verdicts.

Run:

```bash
uv run python -m digitalmodel examples/workflows/on-bottom-stability-f109/input.yml
```

Expected output:

- `examples/workflows/on-bottom-stability-f109/results/input.yml`
