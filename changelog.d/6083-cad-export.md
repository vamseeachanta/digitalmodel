- CAD export (#6083) rounds exact coordinates once to float32, checks polygon
  folds before and after rounding, and rejects invalid coordinates and indices.
  Straight vertices next to the fan start can now be exported in STL and glTF.
