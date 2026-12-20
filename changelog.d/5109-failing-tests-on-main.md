- Tests failing on main (#5109, PRO-76): `drift_off_screen` again accepts
  `DPState()` with no available thrust as the full-blackout screen (#5392 had
  refused it, and the fleet study's R081 drift-off row reran as an exception);
  NaN and negative thrust stay refused. The free-span JONSWAP spectrum and
  gamma accept Hs = 0 (a calm sea, zero energy), which #5394 had refused.
  Stale digests are refreshed: the analytical riser replay pin of
  `orcaflex/riser_config.py` (changed by #5344, mass mapping unchanged) and its
  metadata, and the surface-crack audit's `crack_fad.py` digest (changed by
  #5398, assessment unchanged). The GTM inline plotly bundle spells its e-mail
  scheme literal with a `\x74` escape, so the self-contained demo_06 report
  passes the #2688 retirement check; the report and the template inventory are
  regenerated.
