- solvers.orcaflex: value tests for the mooring comparative analysis, its command line and the
  `OrcaFlexObjects` location and period helpers (#4966). Pretension and fender statistics are
  missing, not computed over the remaining lines, when one value is NaN (a NaN tension gave the
  maximum of the other lines). A line at exactly 10 % from its target counts as converged, as
  the report states and as `Mooring.get_tension_criteria` decides; a missing tension difference
  leaves the convergence rate not evaluated instead of counting the line as not converged. The
  report states the largest deviation as a magnitude, so a slack line at -30 % is no longer hidden
  behind +5 %. An unreadable fender file stops the analysis instead of being left out. The command
  line honours `--pattern`, refuses an empty configuration file and exits with 1 when no result
  file is found. `OrcaFlexObjects` refuses three or more arc lengths (before: the whole line), NaN,
  negative or reversed arc lengths, an end name together with an arc range, an unknown
  `objectExtra` name or section count, and a simulation period list of the wrong length (before:
  no period); a single numeric period now works (before: `TypeError`).
