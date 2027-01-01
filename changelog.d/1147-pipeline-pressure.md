- Pipeline pressure sizing and the default bending lookup grids now use the
  yield strengths from `materials.grades` (#1147). The pipeline library also
  uses PSL2 tensile strengths. In MPa (yield/tensile), X52 moves from 358/455
  to 360/460, X60 from 413/517 to 415/520, X65 from 448/531 to 450/535 and
  X70 from 482/565 to 485/570. The higher strengths can reduce the required
  wall thickness. The published bending comparison retains its recorded inputs.
