- process_piping.b31_wall_thickness (#5051): every refused input is named, with
  its code block where it has one (for example `b31_8.design_factor`). `smys_pa`
  is now checked even when only B31.1 or B31.3 is requested; a NaN was ignored
  before. No thickness changes. The #5051 worked case is pinned in mm.
