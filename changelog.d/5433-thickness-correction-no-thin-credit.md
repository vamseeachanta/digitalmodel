- fatigue: `ThicknessCorrection.apply_thickness_effect` no longer gives a non-DNV S-N curve extra
  life below the 25 mm reference thickness (10 mm, k 0.25, m 3 gave x1.988). All four thickness
  corrections now agree on max((t/25)^k, 1) (#5433).
