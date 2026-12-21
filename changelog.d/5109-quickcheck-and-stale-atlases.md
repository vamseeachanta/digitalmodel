- wall-thickness quickcheck (#5109): the 12.75 in X65 case at 1500 m has a
  minimum wall of 17.102 mm (was 14.910) since #5182, because DNV collapse uses
  the minimum wall t1. The selected wall stays 17.475 mm (SCH 80), at a
  utilisation of 0.933 (was 0.629). The buckle arrestor wall is 25.8 mm (was
  25.5): its formula still lacked the 0.96 material strength factor and the
  1.14 safety class factor, and 25.5 mm gave a propagation utilisation of 1.033.
  The workflow cache also takes the API RP 1111 burst values of #5186. The pile
  capacity and spectral fatigue atlases are rebuilt with unchanged values, and
  the pile atlas now goes stale when `geotechnical/piles.py` changes.
  The multi-code wall-thickness demo results (demo 02) are rebuilt from the
  current checks; no pass or fail verdict changes.
