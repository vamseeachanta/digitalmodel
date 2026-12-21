- FOWT cable citation checks passed for #5570 (#3286) on `desk/dm3286`
  at `bd95b603eb`. Mooring screening advanced from R10 to R11. All five
  static solutions and all 120 matrix entries are unchanged. The module
  now cites DNV-ST-0359 (2025-12) for wind-farm cable scope. Six archived
  DNV-RP-0360 labels (2021-09) have separate corrections to 2016-03,
  amended 2021-10, for static shallow-water service. The wiki check date
  moved from 19 to 21 December 2026. Dynamic applicability and minimum
  bend radius criteria remain not established. The original publication
  records are intact. R11 refreshed the source and report digests. Byte
  counts changed from 7544 to 7758 for the README, 7901 to 8115 for the
  comparison and 13109 to 13348 for the report. All 396 targeted and smoke
  tests passed. The offline fast gate used locked Python 3.12.3 dependencies
  with `UV_NO_SYNC=1` and `FAST_GATE_AU=assetutilities==0.2.0` (tag v0.2.1,
  commit `dcae00f`). It recorded 4304 passes, 15 skips and 2 expected
  failures. Both generated pages matched.
