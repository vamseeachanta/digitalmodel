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

The router checks all requested vessel and draught names before writing.
Each combined `<vessel>_<draught>` name must be unique within the run, ignoring
case. File labels do not distinguish plots. An empty draught list selects
every draught in the vessel file.

Both plotters accept a DataFrame with finite real headings and six finite
amplitude or phase columns. Periods are finite seconds except for the
[OrcaFlex infinite-period endpoint](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Vesseltypes,CheckingRAOs.htm).
The plots omit that endpoint (positive infinity or `Infinity`) even without
period bounds. Frequency tables accept finite nonnegative Hz or rad/s.
Zero frequency represents the same endpoint. The importer converts decimal
exponent notation such as `700e-6` to a finite number before checking every
heading, including unselected headings. Missing samples, including
a fully missing column, stop the plot even outside the selected range.

Use finite directions and two inclusive period bounds, or leave either
list empty to use all available values. Colours repeat when the number
of headings exceeds the palette. Each heading keeps its own legend entry.

Use nonempty printable text for file labels and vessel names. Draught names
also accept finite numbers, dates and times of day. The plotter uses their
text form in titles and escapes special characters in filenames.
For direct calls, set
`Analysis.result_folder` to the output directory and `file_name_for_overwrite`
to a single filename stem. Leading slashes or backslashes on the stem are
ignored. Drives and embedded separators are refused.

The workflow reads and plots the tables. It computes no vessel response and
makes no acceptance judgement.

## Continual improvement

Extend the comparison to published vessel tables with documented units and headings.
