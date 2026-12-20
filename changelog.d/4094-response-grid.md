- Response-caller spectrum grids (#4094, PRO-93): the RAO spectral-fatigue and
  hull-catalog callers sample 0.02 to 8 rad/s with 400 points
  (`RESPONSE_FREQ_MAX`, `RESPONSE_N_POINTS`); doubling both changes their
  results by at most 0.34 % for Tp 3 to 20 s. The legacy 2.0 rad/s grid moved
  energy above 2 rad/s into the band (RAO damage up to 39 % high at Tp 4 s,
  catalog heave held at Hs/2). RAO fatigue reports `grid_doubling_damage_changes`
  and `grid_qualified` per location. The fixed-gain atlas caller keeps 2.0 rad/s
  as a stated truncation: a constant gain converges on no grid. Study:
  `scripts/studies/response_grid_convergence.py`; report:
  `docs/audits/response-grid-convergence-2026-12-20.md`.
