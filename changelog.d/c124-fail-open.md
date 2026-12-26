- Fail-open audit (`docs/audits/fail-open-mooring-marine-fatigue-2026-12-22.md`):
  `mooring_resilience.assess`, the jumper installation status, `evaluate_go_no_go`,
  `weld_fatigue_quickcheck`, `rainflow.fatigue_life` and the real-time
  MRU go/no-go refuse missing, non-finite, boolean or out-of-range inputs instead of
  returning a pass. Results for valid inputs are unchanged.
