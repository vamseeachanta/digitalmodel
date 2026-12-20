- orcaflex (#4278, items 56 and 57): the FOWT watch-circle screen compares the
  minimum bend radius with the smallest radius of the bending-free catenary
  (H / w at the lowest point) instead of a circular-arc radius, and checks the
  chord at the far excursion. Less favourable: the example cable (320 m long,
  90 m rise, 260 m span) fails from a 20 m offset for limits of 4 m to 6 m,
  where it passed before. `arc_bend_radius_m` reports the former value. The
  `fowt_mooring` atlas is rebuilt; its offset axis ends at 25 m because the
  cable folds at 30 m. A folded cable reports an infinite utilisation in the
  parametric sweep.
