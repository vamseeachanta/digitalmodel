- field_development economics (#5235): the NumPy fallback IRR follows the rule
  of worldenergydata #2420. A single rate is the IRR. Of several rates, the IRR
  is the only one at or above zero. Otherwise no IRR is given and `irr_error`
  states the reason. It used `numpy_financial.irr`, which keeps the root
  closest to zero, so a stream ending in decommissioning cost could report a
  negative IRR (-0.2 instead of 0.5 for -100, 230, -120). `EvaluationMetrics`
  gains `irr_error`, `irr_other` and their pre-tax pair.
