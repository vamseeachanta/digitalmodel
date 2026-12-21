- `cad.generators`: new `pipe_run` family, round pipe, tube or bar along centreline points
  with a bend radius at each corner (0 makes a mitre). A negative or non-finite bend radius
  and a bend that does not fit its leg are refused with `ValueError`.
