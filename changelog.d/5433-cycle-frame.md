- structural.fatigue.damage_accumulation (#5433 D2): the linear, modified-Miner
  and nonlinear accumulators read cycle input through one helper. A DataFrame
  without a `count` or `range` column is refused with a ValueError naming the
  column; the linear rule no longer takes a missing count as one cycle per row.
  A 1-D array of ranges (one cycle each) now works in all three.
