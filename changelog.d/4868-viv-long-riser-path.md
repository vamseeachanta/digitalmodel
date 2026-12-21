- viv_screening (#4868): a `long_riser` block gives risers longer than 100 hydrodynamic
  diameters a path in place of rules T1, T2 and T3, which escalated every deepwater riser.
  The unit modal stress of mode n is the pinned-beam value E (OD/2) D (n pi / L)^2 at A/D = 1.
  A mode counts when its power-in length (local reduced velocity 4 to 8) exceeds
  `power_in_fraction` of the length, an assumed input stated in the result with optional
  sensitivity fractions. The damage of the dominant mode, by power-in (integral of U^3), is
  returned with the multi-mode caveat. A share of the allowable damage above 0.10 caps the
  verdict at escalate (T10), and above 1 it fails. In-line lock-in without an in-line model
  still escalates (T6). Without the block the screen is unchanged.
- riser_database (#4866): the sixth-generation drillship tensioner row takes the
  lower-capacity reading, a system rating of all 16 units (225 kips each), as an assumption
  stated in the row's note; the generic-market row stays unconfirmed.
