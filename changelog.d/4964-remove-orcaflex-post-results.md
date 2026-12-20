- orcaflex dead code (#4964, part 2): removed the `solvers/orcaflex/post_results/` package
  (legacy scripts that nothing imports; its parent `OrcaFlexAnalysis.py` imported it under a
  path that never existed) and the top-level `orcaflex_post_process.py`, a byte-identical,
  fully commented copy of `post_process/orcaflex_post_process.py`. The `orcaflex/post_results`
  route leaves `docs/registry/module-routing.yaml`; `check_availability()` no longer reports
  a `post_results` key.
  `imgkit` leaves the runtime dependencies: `post_results` was its only importer.
