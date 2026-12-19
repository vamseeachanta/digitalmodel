- orcaflex dead code (#4964): removed 14 modules that nothing imports, calls or names in
  configuration: the optimiser group (`deploy_production_optimization`,
  `verify_optimization_deployment`, `comprehensive_benchmark`, `memory_optimizer_advanced`,
  `io_optimizer`, `hybrid_processor`, `file_size_profiler`), `OrcaFlexAnalysis.py`,
  `orcaflex_model_linesetup_wizard.py`, `core/migrate_config.py` and four
  `examples_integration` scripts. `OPPTimeSeries` loses its router and RAO chain, which
  referenced undefined names, and `OrcaFlexPostProcess` loses the uncalled
  `_post_process_sequential`. The package no longer exports `BaseAnalysisEngine`,
  `AnalysisConfiguration` and `OrcaFlexPostProcessor`, which always resolved to None.
