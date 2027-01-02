# Generate refusal tests

Run from the repository root with Python and PyYAML. Each command takes a reviewed YAML file. The filename is arbitrary.

```sh
python scripts/reusable/refusal_tests.py rejections examples/refusal_tests/scalar_cases.yaml -o test_inputs.py
python scripts/reusable/refusal_tests.py collisions examples/refusal_tests/case_generators.yaml -o test_ids.py
python scripts/reusable/refusal_tests.py guards examples/refusal_tests/scalar_guards.yaml -o guards.patch
git apply --check guards.patch
python -m pytest -q test_inputs.py test_ids.py
```

Omit `-o` to print the result. Add `--dry` to check the destination and preview the output. Identical files stay untouched. For changed inputs, write to a new file and review the diff.

Each entry under `cases` names one unambiguous, undecorated module-level function in the checkout, under `src/` or the repository root. Supply keyword arguments as plain YAML data. Quote strings that YAML might parse as dates, numbers or booleans. The same checks apply to bounds, baseline arguments and rejection values, with or without a `%YAML 1.2` directive.

The loader refuses base-60 numbers (`12:30`), leading-zero integers (`010`, `08`, `01029`) and plain numbers that PyYAML would read as text (`1e-3`, `0o10`). Use unambiguous decimal values such as `8`, `1029` or `0.001`. Quote a value such as `"08"` or `"1e-3"` to test text rejection. Zero, decimal fractions, digit separators and explicit binary and hexadecimal integers remain valid.

Generation reads the Python syntax tree without importing the target. Running generated tests executes the specified calls, including a baseline with unmodified arguments. Review them for side effects before running pytest.

## Rejections

Use the same schema for scalar refusal, scalar rejection and solver input rejection. Put valid arguments in `kwargs`. Group fields that share expectations under `paths`. For example, `pipes.0.od_m` selects the first pipe's diameter. Each test builds fresh arguments and substitutes one value.

- Give `nonfinite` (NaN and both infinities) and `booleans` (both values) explicit `raises` names and optional `match` regular expressions. Use a specific built-in exception or an error class declared in the target module with a name ending in `Error`.
- For solver fields, also give `accepts` (a list of `int` and/or `float` for the baseline) and `nonnumeric` (None, complex and text probes).
- Each optional `extra` row gives literal prohibited `values`, `raises` and optional `match`. No exceptions are learned from execution.

## Guards

Under `parameters`, supply each diagnostic `label` and one `rule` from `finite`, `positive`, `non_negative` or `in_range`. The last requires finite `low` and `high` bounds. Optional boolean `low_inclusive` and `high_inclusive` follow the validator defaults. Inspect the unified diff for changes in conversion or diagnostic behavior. The command never applies it.

## Collisions

Each named scenario replaces the listed `axes` in the baseline with complete lists. Supply the exact pairs and joined names to exercise. A `reject` policy needs `raises` and optionally `match`. A `unique` policy needs the returned mapping's `id_key` and expected `count` so dropping a case fails too. For writers, name the directory argument in `directory` and omit it from `kwargs`. Each rejected batch must leave pytest's temporary directory empty.
