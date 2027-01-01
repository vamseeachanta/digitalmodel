# Deepwater mudmat installation screening

Run from the repository root with the example dependencies installed.

```sh
uv run python -m digitalmodel examples/workflows/mudmat-installation/input.yml
```

Only `sweep: baseline` is supported. The workflow reruns the public
[demo configuration](../../demos/gtm/inputs/demo_03_mudmat.yml) and its
vessel and mudmat catalogues offline. It leaves the demo's own results alone.
Keep `examples/demos/gtm` in the checkout. The adapter finds it relative to
its own file, so Python callers can work from another directory with only
`src` on `PYTHONPATH`.

The workflow rejects engineering overrides in the YAML file, in
`run_workflow("mudmat-installation", params=...)` or in an inline
`run_workflow(cfg=...)` mapping. Examples include `hs_m`,
`default.Constants.daf_splash` and `default.settings.factor_of_safety`.
The engine raises a `ValueError` and the API returns `status="error"` with
no result hash. Neither writes a new screening summary.

Use only one API input form. When you pass both `cfg` and `params`, the
runner ignores `params`. An override there can therefore go unnoticed.

The `default` block is optional. File, dictionary and embedded runs use
`INFO` when `default.log_level` is omitted. Use `default.config.overwrite.output`
to control output naming. For configured runs leave `Analysis` to the engine.

The engine appends `meta.label` to log and YAML filenames. Use 1 to 64 ASCII
letters, digits, hyphens or underscores, for example `port_starboard`.
An invalid label stops the run before the engine creates output folders.
Put descriptive text such as `Port / starboard` in `title` or `notes` at the
top level or under `meta`. These fields take nonblank text. The `tags` and
`references` fields also accept lists of nonblank text.

Read `results/mudmat_installation_summary.json` beside the input for case
counts, governing phases and phase details. Any NO_GO yields `fail`.
Otherwise any MARGINAL yields `warning` and all GO yields `pass`.
These decisions cover the five installation phases only. A GO case can
exceed the vessel's heavy-lift wave height limit. Check weather limits
separately.

The catalogue values are demo assumptions. The baseline uses the offshore
lift-off factors from `digitalmodel.lifting_lug.code_checks`. That module
attributes them to DNVGL-ST-N001 (2016), Table 16-1. The historical table
is unconfirmed here.

An incomplete sweep raises an error. With the example settings the engine
also writes `results/input.yml`.

In Python, `engine(inputfile="examples/workflows/mudmat-installation/input.yml")`
uses the same input and output paths as the CLI. Passing the example mapping
to `engine(cfg=...)` writes under `results/` in the working directory unless
you set `root_folder`.

For an inline API run, the same baseline needs only the selector and basename.

```python
from digitalmodel.workflow_api.runner import run_workflow

run = run_workflow(cfg={
    "basename": "mudmat_installation",
    "mudmat_installation": {"sweep": "baseline"},
})
```

For `engine(cfg=..., config_flag=False)`, set `Analysis.result_folder` to an
existing directory using a nonblank path string or a `Path`. This direct call
writes only the JSON summary. It accepts no other `Analysis` fields.

Screening result. Verify with a qualified engineer before use.

## Continual improvement

Keep filename restrictions in sync with the configuration manager when its
output naming rules change.
