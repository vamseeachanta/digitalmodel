# Module reports

Each folder here holds one module report. The folder list above is the index of
all reports; each folder's `README.md` says what its report covers.

## Note for report authors

A pull request that adds a module report touches only its own files: the report
folder, its builder in `scripts/reports/`, its tests and its `changelog.d`
fragment. Two such pull requests merge one after the other without a conflict
(issue [#8157](https://github.com/vamseeachanta/digitalmodel/issues/8157)).

A report pull request no longer touches these shared files:

| File | Why it needs no edit |
|---|---|
| `.gitignore` | One pattern set keeps `README.md`, `index.html`, `changes.json`, `results.json`, `manifest.json`, `build_report.py`, `build_worked_example.py`, `generate_report.py`, `source_register.json` and `sources.json` in every folder here, and `scripts/reports/build_*_module_report.py`. Every other file stays ignored. Add a named line only for a file outside that set. |
| `docs/README.md` | This folder is the index. The table there lists only the reports merged before #8157. |
| `docs/audits/capability-report-inventory.json` and `.html` | They store the reviewed observations and the counts derived from them. The discovery counts, which change with every tracked HTML page, are built after each merge by the `Main after merge` workflow (artifact `capability-report-inventory`) and checked on every pull request by `tests/reporting/test_capability_report_inventory.py`. |

Edit the inventory only to add or change a reviewed observation, and then
rebuild both files:

```
uv run --no-project python scripts/reporting/capability_report_inventory.py --root . \
  --observations docs/audits/capability-report-inventory.json --out-dir docs/audits
```

A test that checks a report is listed should check that its folder holds
`index.html`, not that `docs/README.md` names it.
