- fatigue (#4949): factors without a held source (splash-zone 0.7, seawater-CP
  endurance 0.9, marginal-potential penalty, class-independent CP and
  free-corrosion estimates, temperature approximation, cruciform, fillet-toe and
  groove SCFs) are named in `assumptions` of the result; `FatigueCheckLocation`
  gives NOT_EVALUATED instead of PASS when a location rests on one. The
  ISO 19902 seawater-with-CP records state their knee jump (life x1.349 to
  x1.370); the constants are unchanged because ISO 19902:2020 is not held.
- solvers.orcaflex.modular_generator (#4954): stinger roller supports are written
  at the stinger origin y; regeneration removes stale generator include files;
  the post-check refuses an undefined support type.
