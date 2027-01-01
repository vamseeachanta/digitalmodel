- geotechnical.pipe_soil_inputs (#7322): `case_embedment` computes the static
  as-laid embedment of a neutral pipe-soil case from the case's own soil values
  and a caller-given seawater unit weight with its source, and
  `pipe_soil_case_matrix` adds it to each case when that unit weight is given.
  With the committed seabed rows every case is `not established` and names the
  missing input (GoM clay: unit weight; Onsøy: su profile from the mudline;
  Øysand: ranged unit weight and qualified friction angle).
