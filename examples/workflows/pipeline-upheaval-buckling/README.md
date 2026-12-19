# Pipeline Upheaval Buckling Workflow

Screens buried pipeline upheaval buckling using the existing pipeline buckling calculations and a bundled cover/download requirement.

The force in the result is the fully restrained effective force, DNV-RP-F110 (October 2007) Eq. 7. The required download is an input: it is not calculated here. Give it as `required_download: {value: ..., unit: N/m}` or with `unit: lbf/in`; without it the cover check reads `Not evaluated`. The result states the downloads in N/m. The available download is unfactored.

The former key `required_download_N_m` is refused: it was compared in lbf/in despite its name (1 lbf/in = 175.13 N/m).

Run:

```bash
uv run python -m digitalmodel examples/workflows/pipeline-upheaval-buckling/input.yml
```

Expected outputs:

- `examples/workflows/pipeline-upheaval-buckling/results/input.yml`
- `examples/workflows/pipeline-upheaval-buckling/results/input_upheaval_buckling.csv`
