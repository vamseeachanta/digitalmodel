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

## Public incident record

Give each HTML page one row in [the relevance table](../hse-relevance.yml).
Use the module folder name and, for a page other than `index.html`, its path
within that folder. Include the failure mode only when an incident could
inform a check on the page. Both the check and refresh require a mode from
the snapshot or the reviewed `MODES_WITHOUT_DATA` set in the script.
The five pilot builders call `public_incident_record` in their results
section. Their manifests bind the renderer and [the snapshot](../hse-incidents.json).
Run the offline check from the repository root.

```sh
python scripts/reusable/hse_incidents.py --check
```

To rebuild the snapshot and relevance counts, use a clean worldenergydata checkout at the
snapshot's `worldenergydata_commit`. Run the following command with that
checkout's Python environment, then use the digitalmodel environment for
the check above and the five rebuild commands in the report folders.

```sh
python scripts/reusable/hse_incidents.py --refresh "$WORLDENERGYDATA"
```

The upstream reader checks the offshore CSV against its manifest. The read
counts cover all rows in the source files. Each check counts a source record
ID once across all equipment classes. The same record may inform several
checks. Never sum counts across modules.

- Drilling riser uses events mentioning “disconnect” or the code “EDS”,
  including drift-offs. The source does not always state whether a disconnect
  was planned. A production riser classification on any row excludes the
  whole record from this check.
- Mooring and well control use the loss of station and loss of well control
  codes. Anchor contact alone gives no evidence of station loss.
- Pipeline uses offshore PHMSA records from the curated Kaggle copy and BSEE
  events that mention pipelines or subsea leaks. The latter can lack equipment
  details.
- Lifting uses lifting and dropped-object codes. The fluid spill and the deck
  opening matched words in the classifier without identifying a lifting event.

The BSEE counts use the 19 December 2026 extract recorded in the
[equipment table manifest](https://github.com/vamseeachanta/worldenergydata/blob/13b6c3734ce6ae0c7d7c673c3597b4284b287446/data/modules/hse/equipment_failures/manifest.json).
The case notes use the [22 October 2026 BSEE file](../bsee-2026-10-22/mv_acc_investigations.txt)
archived here because BSEE updates its download. Its SHA-256 matches the
[upstream manifest](https://github.com/vamseeachanta/worldenergydata/blob/13b6c3734ce6ae0c7d7c673c3597b4284b287446/reports/hse/incinv-manifest.json).
Line numbers include the header.

- [Line 522](../bsee-2026-10-22/mv_acc_investigations.txt#L522) is the only MC 252 entry, dated 15 November 2009. No row is dated 20 April 2010.
- [Line 1769](../bsee-2026-10-22/mv_acc_investigations.txt#L1769) lists only “Required Muster” for ST 220 on 23 July 2013.
- [Line 653](../bsee-2026-10-22/mv_acc_investigations.txt#L653) lists only “Pollution” for GC 248 on 12 May 2016, the day after the leak began.

Applying the pinned upstream `classify_bsee` function and this builder’s
`select_pilots` to the October file gives the same BSEE record IDs for
well control and pipeline damage as the December equipment table.
The case notes apply only to the reviewed table digest. Before updating
`REVIEWED_TABLE`, compare each case by date, block and lease against the new
source and selections. Keep the notes separate from the counts and ranking.

A gap of three or more years between the newest match and the latest event
in the source data triggers a note on the limits of the record.

The two most severe examples exclude the newest pair, following the upstream
grounding method. The ranking uses BSEE event text or PHMSA consequence
fields and breaks ties by date. Only coded causes can appear for this
snapshot. The renderer rejects unfamiliar event wording and cause details
until reviewed. The other failure modes in the table are candidates for
review, including riser disconnects where a fatigue mechanism is unconfirmed.

## Continual improvement

Reconcile equipment matches with investigated cases by date and block to
identify generic event types that miss the equipment name.
