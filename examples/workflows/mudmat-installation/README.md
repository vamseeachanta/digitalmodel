# Deepwater mudmat installation screening

Run from the repository root with the example dependencies installed.

```sh
uv run python -m digitalmodel examples/workflows/mudmat-installation/input.yml
```

Only `sweep: baseline` is supported. The workflow reruns the public
[demo configuration](../../demos/gtm/inputs/demo_03_mudmat.yml) and its
vessel and mudmat catalogues offline. It leaves the demo's own results alone.

The YAML input and `run_workflow` reject engineering overrides at any depth.
This includes `hs_m`, `default.Constants.daf_splash` and
`default.settings.factor_of_safety`. The engine raises a `ValueError` and
the API returns `status="error"` with no result hash. Neither writes a new
screening summary.

Use `default.log_level` for logging and `default.config.overwrite.output` for
the engine's output naming. Leave `Analysis` to the engine. Descriptive fields
such as `title` and `notes` take nonblank text at the top level or under
`meta`. The `tags` and `references` fields also accept lists of nonblank text.

Read `results/mudmat_installation_summary.json` beside the input for case
counts, governing phases and phase details. Any NO_GO yields `fail`.
Otherwise any MARGINAL yields `warning` and all GO yields `pass`.
An incomplete sweep raises an error. With the example settings the engine
also writes `results/input.yml`.

Screening result. Verify with a qualified engineer before use.
