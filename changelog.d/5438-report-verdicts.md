- reporting: report, table, chart and summary writers no longer show a failing, missing or
  not-evaluated result as a pass, a green colour, a zero, an empty cell or "nan"; a missing result
  reads "not evaluated", a value that rounds onto its limit beside a fail shows one more digit, and
  headlines name the worst case. Shared helper `digitalmodel.reporting.display`; the list of the
  writers checked is `docs/audits/report-verdicts-2026-12-20.md` (#5438).
