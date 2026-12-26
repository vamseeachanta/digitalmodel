# Cathodic protection formula kernel module report

The [module report](index.html) reviews the shared sacrificial-anode formula
kernel `src/digitalmodel/cathodic_protection/_kernels.py`, works one synthetic
anode design by hand (demand, mass, resistance, output and counts), and sweeps
water resistivity and anode length over radius. It records one fixed defect
(an extra anode for an exact multiple, fixed in the kernel and in three
routes that counted on their own), one finding answered from DNV-RP-B401
(2010) 6.4.5 and four open findings. The table modules and workflows of the
package are outside this report.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_cathodic_protection_module_report.py --output-dir docs/reports/modules/cathodic_protection
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_cathodic_protection_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.
