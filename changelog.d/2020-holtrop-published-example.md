- naval_architecture.holtrop_mennen (#2020): the calculation now reproduces the
  numerical example of Holtrop and Mennen (1982), 1792.19 kN against 1793.26 kN
  printed; it gave 1812.13 kN. Corrected against the paper: bulb height in c3,
  midship coefficient in c5, wave exponent m2, the 0.15 V² term of the bulb
  Froude number, the cube root in c15, and c2 and forward draught in the
  correlation allowance. `coeff_c3` needs `hb`, `coeff_c5` takes `cm` in place of
  `cwp`, and `correlation_allowance` needs the forward draught. Inputs outside
  the method raise ValueError; `range_flags` lists hull proportions outside its
  stated range.
