- subsea.on_bottom_stability (#5205): **Breaking:** the unused export
  `GAMMA_SC_NORMAL = 1.1` is removed. DNV-RP-F109 (October 2010) Tables 3-5 to
  3-8 give 1.32 to 1.64 for the normal safety class; 1.1 is in none of them.
  Pass the table value as `gamma_SC`. The F109 example workflow now uses 1.41
  (Table 3-6, Gulf of Mexico, sand) and is reported not laterally stable
  (utilisation 1.28, was 0.996). Two example reports now use 1.32 (Table 3-5)
  and the clause 3.6.2 equation; lateral utilisation is 0.607 (was 0.435) and
  0.714 (was 0.539).
