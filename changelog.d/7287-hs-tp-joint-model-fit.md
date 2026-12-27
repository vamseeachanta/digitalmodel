- parametrics.hs_tp_fit (#7287): `fit_hs_tp_joint_model` and `fit_hs_tp_record`
  fit the parametric Hs-Tp joint model (3-parameter Weibull Hs by moments or
  maximum likelihood; log-normal Tp given Hs, form attributed to Bitner-Gregersen and Haver (1991),
  assumed: the publisher's text was not seen)
  to a held hourly record. The fit reports model-against-record Hs quantiles,
  the fraction of hours below the fitted location and bin residuals.
