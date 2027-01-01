- solvers.openfoam.warm_start.admissibility (#7056): A1 fit-vs-cycle agreement, A6
  speed difference and the A7 cell-count fallback use the shared `relative_error`
  criterion (`FIT_CYCLE_AGREEMENT`, `speed_hop_criterion`, `CELL_COUNT_MATCH`) with
  recorded limit and floor provenance; limits unchanged. Exact arithmetic makes a
  speed hop of exactly `max_du` pass (1.0 to 1.1 m/s was refused by float rounding).
