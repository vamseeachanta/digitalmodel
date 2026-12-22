- synthetic_rope_mooring_fatigue (#2744): refuses tensions that cannot belong to one line
  (mean at or above MBL, minimum above mean, a range above MBL, a trough below the minimum
  tension, or a peak mean + range/2 above MBL, each bin taken as symmetric about the mean);
  the limits are inclusive and compared in decimal arithmetic on the stated mean, minimum,
  range and MBL, so an exact boundary such as 500.2 - 500 = 0.4 / 2 or 100.2 + 0.8 / 2 = 100.6
  is accepted and a range 1 + 1e-12 larger is refused; a line labelled `SYNTHETIC` needs its own T-N curve and creep model, as HMPE does.
  The atlas query for synthetic rope states that creep and compression are not evaluated.
