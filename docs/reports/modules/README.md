# Module reports

Each folder here holds one module report. The folder list above is the index of
all reports. Most folders hold a `README.md` that says what the report covers
and an `index.html`. Four older reports predate that layout and have no table
row in `docs/README.md` either: `fender_design` (no `README.md` or
`index.html`; its pages are `fender-design-generic.*`), `gis` and
`riserfatigue` (no `README.md` or `index.html`; the page is `report.html`) and
`vesselseakeeping` (no `README.md`).

## Note for report authors

A pull request that adds a module report no longer edits the three shared
files in the first table below, so two report pull requests do not conflict
there (issue [#8157](https://github.com/vamseeachanta/digitalmodel/issues/8157)).
It still edits the shared files in the second table, and two reports whose
entries fall in the same place in one of them can still conflict.

A report pull request no longer touches these shared files:

| File | Why it needs no edit |
|---|---|
| `.gitignore` | One pattern set keeps `README.md`, `index.html`, `changes.json`, `results.json`, `manifest.json`, `build_report.py`, `build_worked_example.py`, `generate_report.py`, `source_register.json` and `sources.json` in every folder here, and `scripts/reports/build_*_module_report.py`. Every other file stays ignored. Add a named line only for a file outside that set. |
| `docs/README.md` | This folder is the index. The table there lists only the reports merged before #8157. |
| `docs/audits/capability-report-inventory.json` and `.html` | They store the reviewed observations and the counts derived from them. The discovery counts, which change with every tracked HTML page, are built after each merge by the `Main after merge` workflow (artifact `capability-report-inventory`) and checked on every pull request by `tests/reporting/test_capability_report_inventory.py`. |

A report pull request still edits these shared files:

| File | When |
|---|---|
| `scripts/generated_html_ownership.py` | When the builder's text holds `docs`, `api` and `html`, as most do: add the builder to `DISCOVERY_FALSE_POSITIVES` with a reason, or `scripts/check_generated_html.py` reports an unregistered candidate generator. |
| `scripts/ci/orphan_exceptions.toml` | Only when no automatic domain command selects one of the report's test files: list that file under `[[unselected]]`. |

Edit the inventory only to add or change a reviewed observation, and then
rebuild both files:

```
uv run --no-project python scripts/reporting/capability_report_inventory.py --root . \
  --observations docs/audits/capability-report-inventory.json --out-dir docs/audits
```

A test that checks a new report is listed should check that its folder holds
`index.html`, not that `docs/README.md` names it. `check_delivery` in
`scripts/reports/module_report_kit.py`, which every kit report test runs, no
longer looks for a `docs/README.md` row. Rows added before #8157 stay in the
table.

## Reports built at read time

A report folder that holds `history/` commits only `README.md`, `.gitignore`
and one `history/<name>.json` file per revision row. Its `index.html`,
`results.json`, `changes.json` and `manifest.json` are built, never committed,
so a pull request that edits a bound source or adds a revision changes no file
that another pull request also changes. Build them into the folder with

```
PYTHONPATH=src python scripts/reports/build_module_reports.py --slug <slug>
```

or download the `module-reports` artifact of the `Main after merge` run.
Record a revision as a new file `history/<date>-<topic>.json` holding `date`
and `change`, and `reviewed_source_revision` when the review moves to another
commit. Leave out `revision`: the build gives the next letter. The first family
built this way is energy-production: `foam_system`, `process_diagrams` and
`process_piping`. Move another kit report with
`python scripts/reports/migrate_report_history.py convert <slug>`.
