- solvers.orcaflex.orcaflex_api (#5219): the 21 modules in `src/` that imported
  `OrcFxAPI` at module scope now reach it through the gate (`lazy_api()` and
  `available()`), so `configure()` can still select the OrcaFlex version after they
  are imported. A test bans any new module-scope import in `src/`. `available()`
  reports False when `sys.modules["OrcFxAPI"]` is None, and `api()`/`record()`
  record a binding the caller imported before the gate (`imported_before_gate`)
  instead of raising; an explicit `configure()` in that state still raises.
