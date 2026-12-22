- docs/oss-landscape/hydro-mooring.md (#5778, #5779, #5780): scored open-source
  landscape for hydrodynamics, mooring and floating systems, with an optional
  MoorDyn pilot (`scripts/oss_pilots/moordyn_catenary_pilot.py`) that matches the
  repository catenary solver within 0.083 % at 40 segments. No engineering number changes.
- scripts/oss_pilots/time_packages.py (#5778, #5779): times the repository solvers,
  MoorPy, MoorDyn, Capytaine, pyHAMS and wavespectra on shared worked examples and
  reports each time with its agreement; the landscape document assigns each job to
  a tool from these timings.
