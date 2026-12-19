- sn_library (#5230): BS 7608 in-air classes B, D, E, F, F2, G and G2 change
  slope at 5e7 cycles to m + 2, per BS 7608:2014 clause 16.4 and the Table 18
  Sov column, as C and W1 already did. They changed at 1e7, which overstated
  life below Sov by 2.92 times for D to G2. Class B free corrosion takes the
  class C curve (m = 3.5, life / 3) per 16.3.4 and Table 20. It used class B's
  own curve, which gave 2.36 times the life at 100 MPa.
