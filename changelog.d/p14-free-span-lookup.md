- lookup (P14): free-span VIV onset and allowable span lookup tables
  (`digitalmodel.lookup.free_span`, `scripts/lookup/build_free_span_table.py`,
  docs/lookup/free_span). The tables check 64 and 20 invariants per cell, plus
  tangency probes that find #6261 (the in-line allowable-length search steps
  over a narrow failing window). `lookup` no longer trusts a value that mixes
  finite and infinite or NaN corners, refuses unknown output columns, and runs
  a table's own `lookup_check`; the free-span tables use it to refuse span
  limits interpolated past the Euler length.
