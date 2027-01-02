- geotechnical.pipe_embedment (#7322, follow-up to #8099): when the final
  bisection bracket of `static_embedment_method1` straddles the fit boundary
  rho B / su0 = 10, the weight is compared with Qv at that boundary instead of
  judging the bracket's midpoint. Example: D 0.5 m, su 0.03 + 1.0 z kPa,
  gamma' 6 kN/m3 (x = 10 at z = 0.05 m, Qv 0.17013 kN/m): W 0.170129475368
  kN/m, above Qv there, is now refused (was 0.05 m); D 0.85 m, su 0.04 + 1.0 z
  kPa, W equal to Qv(0.05 m) = 0.27444 kN/m now gives 0.05 m (was refused).
  The source note now says groundhog 0.15.0 cites DNV-RP-F114 for the method;
  that its F arrays come from a DNV figure is assumed (groundhog states no
  origin).
