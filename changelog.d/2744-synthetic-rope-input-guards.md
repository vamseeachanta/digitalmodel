- synthetic_rope_mooring_fatigue (#2744): refuses tensions that cannot belong to one line
  (mean at or above MBL, minimum above mean, a range above MBL, or a trough below the minimum
  tension); a line labelled `SYNTHETIC` needs its own T-N curve and creep model, as HMPE does.
  The atlas query for synthetic rope states that creep and compression are not evaluated.
