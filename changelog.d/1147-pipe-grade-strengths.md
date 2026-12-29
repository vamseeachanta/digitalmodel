- The pipe catalogue and wall-thickness sweep now use the yield and PSL2
  tensile strengths from `digitalmodel.materials.grades` (#1147). In MPa
  (yield/tensile), X42 moves from 289/414 to 290/415, X52 from 359/455 to
  360/460, X60 from 414/517 to 415/520, X65 from 448/531 to 450/535, X70
  from 483/565 to 485/570 and X80 from 552/621 to 555/625. The sweep uses
  these values in Pa. The higher strengths can change pressure selection
  and wall-thickness verdicts near a limit.
