- orcaflex.code_check_engine (#3280): `check_api_rp_2rd` and
  `check_dnv_os_f201` decide pass or fail on the unrounded utilisation, so a
  direct call at 1.00004 fails (it passed as 1.0). They refuse an unusable pipe,
  a nonfinite load, a nonzero pressure and a DNV condition factor other than 1.0,
  none of which the criteria use. An empty or NaN `UtilisationEnvelope` does not
  pass. Reported utilisations are unchanged; the two atlases built on this engine
  are rebuilt with identical grids.
