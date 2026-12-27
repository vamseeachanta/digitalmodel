# Displacement RAO read-across

The example plots the displacement RAOs of two vessel types, a reference barge
and a candidate barge, so their amplitudes and phases can be read across.
Both files under `data/` are synthetic. They use the OrcaFlex vessel-type
layout and describe no real hull; they carry no hull-form or diffraction basis.

Run the offline workflow from the repository root, because the file names in
`input.yml` are relative to it.

```sh
uv run python -m digitalmodel examples/workflows/rao-read-across/input.yml
```

The run writes one amplitude and one phase HTML plot per vessel and draught
inside `results/`, named `input_<vessel>_<draught>_rao_amp.html` and
`input_<vessel>_<draught>_rao_phase.html`. Units: periods in s, translations
in m/m, rotations in deg/m and phases in deg.

The workflow reads and plots the tables. It computes no vessel response and
makes no acceptance judgement.
