- data_procurement (#5426): catalogue rows checked against their dimensions and the formulas in
  this repository. The riser pipe catalogue took the nominal size as the outside diameter for
  NPS 2 to 12, so burst pressure was 6 to 19 % high and collapse pressure 20 to 67 % high
  (NPS 2 SCH 40 X52: 55.29 MPa, now 46.56 MPa); outside diameters and walls now come from the
  ASME B36.10M table in `materials.line_pipe`, and walls that table does not hold are marked
  not confirmed. The chain catalogue's breaking load used 3 d² x 44 (76 mm R3: 762 kN); it now
  uses c d² (44 − 0.08 d) with the grade coefficients of the OrcaFlex mooring router (4884 kN),
  with mass and EA from the same router; R6 has no coefficient and is not offered.
  `find_for_chain` sized connectors to the old chain MBL, about 15 % of the true value, and now
  uses the chain formula. Wire rope, synthetic rope and connector strengths have no source in
  the repository and warn on selection. Four submerged weights in
  `orcaflex/data/synthetic_rope_profiles.yml` were 84 to 90 % low, and the 51 mm Vicinay rows
  of the AQWA chain table were 34 % below the ORQ formula the rest of the series follows.
