- lookup.table: a bool or text output is a flag even when not listed (never
  interpolated); flags compare by value, so step and regime columns work; a NaN
  at a weighted corner of a requested output sets `nan_outputs` and the result
  is not trusted; a point key the table neither sweeps nor fixes at that value
  raises ValueError; duplicate output names are dropped.
