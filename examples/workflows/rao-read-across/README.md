# Displacement RAO read-across

The example plots the displacement RAOs of two vessel types, a reference barge
and a candidate barge, so their amplitudes and phases can be read across.
Both files under `data/` are synthetic. They use the OrcaFlex vessel-type
layout. The tables are illustrative and have no hull-form or diffraction basis.

Run the offline workflow from the repository root, because the file names in
`input.yml` are relative to it.

```sh
uv run python -m digitalmodel examples/workflows/rao-read-across/input.yml
```

The run writes one amplitude and one phase HTML plot per vessel and draught
inside `results/`, named `input_<vessel>_<draught>_rao_amp.html` and
`input_<vessel>_<draught>_rao_phase.html`. Periods are in s, translations
in m/m, rotations in deg/m and phases in deg.

Both plotters accept a DataFrame with finite real headings, periods and six
response columns for the requested plot. Missing samples, including a fully
missing column, stop that plot. Use finite directions and two inclusive
period bounds, or leave either list empty to use all available values.

Use nonempty text for vessel and draught names. For direct calls, set
`Analysis.result_folder` to the output directory and `file_name_for_overwrite`
to a single filename stem. Leading slashes or backslashes on the stem are
ignored. Drives and embedded separators are refused.

The workflow reads and plots the tables. It computes no vessel response and
makes no acceptance judgement.
