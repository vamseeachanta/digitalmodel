# Follow-up branch checks, 21 December 2026

All eight local branches contain their reviewed heads and main at
`3408ad01fa86`. Each still adds work beyond main. No engineering values
changed during conflict resolution.

| PR | Reviewed head | Local head | What the checks cover | Passed | Skipped |
| --- | --- | --- | --- | ---: | ---: |
| #5552 | `888c5ef64905` | `9bd8825c8c1b` | Demo 4 checks DB30 alongside three more barges and keeps the illustrative sweep separate. | 80 | 0 |
| #5556 | `9f1292bd4881` | `bcba13190516` | The vessel catalogue retains Wind Orca and distinguishes tandem lifts from main crane ratings. | 48 | 0 |
| #5557 | `dc1b1b8d4ae7` | `d6d7ff270273` | Demo 2 keeps phase gaps in both comparison views. The template inventory matches the report. | 69 | 0 |
| #5558 | `194bf8faa8f7` | `b0ef90cdb2e1` | The VIV notebook runs beside the guide and retains its scaling checks. | 66 | 0 |
| #5544 | `cac6f4d00aba` | `9ce2ffbdad58` | Selection handles relative paths and falls back to the full unit for modules without readers. | 353 | 0 |
| #5532 | `888b6865236a` | `888b6865236a` | The reviewed merge already includes main. The pad eye and offshore container report tests pass. | 22 | 0 |
| #5525 | `78afcac6ae8e` | `3d5403889672` | Docs and atlas workflow filters coexist with module selection. | 417 | 0 |
| #4744 | `99e04f3d31fb` | `6ea92f997829` | OpenFOAM runtime selection and solver scripts. The live cylinder test requires OpenFOAM. | 864 | 1 |

Counts are from local Python 3.12 runs. For #4744, the engineering register
step in [Quality Gates](https://github.com/vamseeachanta/digitalmodel/actions/runs/50756639975/job/156625741947)
flagged two unsupported descriptions in the Gmsh bridge plan. The same
check against main reported zero findings across 25 files after the edit.

## Demo 2 inventory overlap

Both #5532 and #5557 update the same entry in
`config/report_template_consumers.json`. A trial merge reports a conflict
there. When combining the changes, keep the digest for the comparison
report from #5557 and verify it with
`python3.12 scripts/maintenance/report_template_inventory.py --check`.
