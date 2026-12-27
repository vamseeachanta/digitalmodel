# Walk-to-work gangway module report

The [module report](index.html) reviews `marine_ops/w2w_gangway`: the landing
lever arms, the gangway envelope, the relative landing RAO and the
significant-amplitude operability screen. It works a synthetic vessel pair by
hand (relative RAO, heave, inclination and velocity limits, weighted
operability and persistence) and sweeps the peak period. Acceleration with
a constant response remains sensitive to the supplied bandwidth. Every equipment limit
is an input; the report approves no operation.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_w2w_gangway_module_report.py --output-dir docs/reports/modules/w2w_gangway
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_w2w_gangway_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.
