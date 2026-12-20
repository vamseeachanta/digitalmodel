- Counterparts of assetutilities defects #317 to #333. Wrong results fixed: the OrcaFlex SCR template
  (`build_scr_model`) and `estimate_scr_hang_off_angle` use the catenary instead of a straight line; the
  pipelay example uses the horizontal tension and refuses a tension that cannot hold the pipe; the
  vertical-riser SMUS is converted from psi once, not twice; a free span at or beyond its Euler load has no
  natural frequency (ValueError, was 0 Hz). Refused with ValueError: negative or non-finite cycles and
  ranges in the Miner sums, incidental pressure, ovality, water depth, casing and riser geometry, anode
  mass and intervention durations. The psi factor follows the exact definitions (6894.757293168 Pa); the
  riser-joint explorer changes in one cell (672.7 to 672.6 mm). Atlases `free_span` and
  `span_rectification` are rebuilt with the same values.
