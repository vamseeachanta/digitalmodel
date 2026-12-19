# Pipeline Upheaval Buckling Workflow

Screens buried pipeline upheaval buckling using the existing pipeline buckling calculations and a bundled cover/download requirement.

The force in the result is the fully restrained effective force, DNV-RP-F110 (October 2007) Eq. 7. The required download is an input: it is not calculated here. Without `required_download_N_m` the cover check reads `Not evaluated`. The available download is unfactored.

Run:

```bash
uv run python -m digitalmodel examples/workflows/pipeline-upheaval-buckling/input.yml
```

Expected outputs:

- `examples/workflows/pipeline-upheaval-buckling/results/input.yml`
- `examples/workflows/pipeline-upheaval-buckling/results/input_upheaval_buckling.csv`
