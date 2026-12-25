- structural.fe deck patch (#6788): `DeckPatch` holds one stiffened deck patch
  (plate, flat-bar stiffeners, footprint load, explicit edge supports, optional
  buckling step) in mm, N, MPa; `build_mesh` gives one 8-node shell mesh and
  `write_apdl` (SHELL281) and `write_calculix` (S8R, existing `INPWriter`)
  write it with identical node ids, coordinates and connectivity. Footprint
  loads are consistent nodal forces whose total equals the input. Girders and
  the pedestal shell remain open.
