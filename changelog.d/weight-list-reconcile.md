- naval_architecture.weight_list_reconcile: reconcile two weight lists item by item. It
  lists matched items, items in one list only, items counted twice (inside a group total
  and again on their own), sign errors, unit mismatches (t, LT, ST, kN; m, ft) and datum
  offsets or reversed axes. Each item gets its effect on weight and on LCG, TCG and VCG by
  moments, and the effects add up exactly to the total difference. It includes a reader
  for stability-program `WEIGHT w, lcg[a|f], tcg, vcg` lines and a command line that
  writes Markdown and CSV.
