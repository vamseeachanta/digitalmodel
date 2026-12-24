- orcaflex dead code (#4964, part 4): removed seven modules (3,278 lines) that no source, script, example,
  configuration, entry point or workflow-registry entry imports: `core/analysis_engine.py`
  and `core/registry.py` (only the analysis engine used the registry), `opp_time_series_v2.py`
  with `time_trace_processor.py` (only the V2 class used the processor), and the
  `examples_integration` scripts `complete_downloader.py`, `integrate_downloaded_examples.py`
  and `run_full_conversion.py`. The tests that exercised only these modules go with them.
  `digitalmodel.solvers.orcaflex.core` no longer exports `ComponentRegistry`,
  `register_component` and `get_component`; importing one of them, or one of the former
  package exports `BaseAnalysisEngine`, `AnalysisConfiguration` and `OrcaFlexPostProcessor`,
  raises `ImportError` naming #4964. `mooring_tension_iteration/` stays: the #4952 hand-value
  tests and open issue #1318 use it. Both `orcaflex_optimized_parallel` modules stay: they
  differ, and the second backs an example and its contract tests.
