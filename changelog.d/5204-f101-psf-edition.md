- asset_integrity.dnv_rp_f101 (#5204): `dnv_f101_psf` offers the DNV-RP-F101
  (October 2010) factors, Tables 3-2 and 3-8, with `edition="2010"`. For the
  #5204 pipe they allow 24.05 MPa (normal) and 22.14 MPa (high); the 2015 table
  values gave 27.62 and 25.31 MPa. **Breaking:** `edition`, `safety_class`,
  `measurement_method` and `std_rel_depth` have no defaults, and
  `gamma_m_factor` and `gamma_d_factor` need `edition`. The 2015 values are not
  checked against a held copy, so a result that uses them gives no pass. The
  result names the edition; it was labelled 2021.
