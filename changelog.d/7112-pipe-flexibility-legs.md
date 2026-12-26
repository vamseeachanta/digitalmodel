- process_piping.pipe_flexibility (#7112, F15 to F17): `guided_cantilever_leg` refuses
  with ValueError a leg whose L^3 is not a finite normal float (it raised
  ZeroDivisionError for a 1e-200 m leg and OverflowError for a 1e300 m leg) and any
  non-finite result; `screen_flexibility` and `pipe_flexibility_screen` refuse a string
  leg list and a non-number or Boolean leg. Module report revision S.
