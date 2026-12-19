- solvers/orcaflex: `OrcaFlexCustomAnalysis.process_summary_by_model_and_cfg` reads the
  iterate column's `StaticResult` from the solved model (optionally at an `ArcLength`)
  and raises when no finite number is returned. `iterate_to_target_value` checks the
  column before the first solve, raises when two iterations give the same output or the
  target is not reached in `max_iterations`, and returns the converged output (#1629).
