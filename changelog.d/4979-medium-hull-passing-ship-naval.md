- hull library and parametric hull analysis (#4979, HL-09 to HL-23): invalid,
  non-finite or out-of-range input raises instead of giving a clamped, default
  or label-only result. `HullProfile` needs finite values, draft within depth and
  offsets up to the design draft. `dnv_shallow_water_factor` refuses h/T below
  1.05 and an unknown DOF. `hull_profile_to_vessel_config` needs a block
  coefficient. `generate_profiles` refuses an unknown scale key. Hull lookup
  reports `displacement_ratio` and refuses a target with no similar hull.
  `MeshFamilyMember.panel_ratio` gives the mesh density as built, and the BEM
  sweep records its assumed centre of gravity.
- passing_ship (#4979, PS-07): the CLI exits 1 when a file gives no result or a
  batch matches no file, and names the files on stderr.
- planing_hull (#4979, PS-15): `compute_rao` fits the harmonics at the encounter
  frequency instead of reading the nearest FFT bin, and gives the phase from the
  wave crest. For a 0.61 m hull at 3 m/s and 4 rad/s over 10 periods the heave
  RAO changes from 15.69 to 22.37 and the pitch RAO from 16.39 to 22.85. Mass and
  pitch inertia can be given; estimated values are named in
  `PlaningRAO.assumptions`.
- river_currents and wave_spectrum (#4979, PS-17, PS-22): river profiles need
  finite input and a stated velocity or roughness. The wave-spectrum workflow
  needs `gamma` for JONSWAP and an integer `num`, and reports
  `band_energy_fraction`.
- naval_architecture (#4979, NA-12, NA-17, NA-18, NB-05, NB-06, NB-21): the Smith
  solver raises without a force balance and reports `hogging_peak_reached` and
  `sagging_peak_reached`. `ingest_3dm` needs explicit hull layers with appendage
  layers and refuses a partly meshed Brep unless `allow_partial_mesh` is set.
  Manoeuvring and rudder-stock inputs are checked, and the manoeuvring workflow
  needs its wind and inflow coefficients.
