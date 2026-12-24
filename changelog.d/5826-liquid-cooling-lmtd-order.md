- thermal.liquid_cooling (#5826, follow-up to #5926): the LMTD now puts the larger
  terminal difference first, so a near-zero gap gives the same result in either
  order (one case had UA 0.615 % low), and a subnormal gap no longer returns NaN.
