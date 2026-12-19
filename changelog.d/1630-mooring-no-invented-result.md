- orcaflex comprehensive mooring analysis (#1630): no invented result is
  returned. `GroupComparator.compare_metrics` and `rank_configurations` are
  calculated from the runs (they returned 0.0 and empty lists).
  `identify_trends`, the three `Visualizer` plots and LLM context extraction
  raise NotImplementedError. `assess_convergence` no longer gives a fixed 5 %
  adjustment, 3 iterations and a confidence level, and no lines is not
  converged. `apply_standards` no longer returns uncited safety factors.
