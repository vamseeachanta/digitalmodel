- asset_integrity.dnv_rp_f101 (#6250): `dnv_f101_single_defect`, `dnv_f101_psf` and
  `dnv_f101_interacting` raise ValueError when the wall is half the outside diameter
  or more (2t >= D, no pipe bore) instead of returning a burst capacity.
