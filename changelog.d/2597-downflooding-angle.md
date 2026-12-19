- naval_architecture (#2597): the IMO IS Code 2008 Part A 2.2 screen no longer
  passes without a downflooding angle. `check_imo_intact`,
  `check_imo_intact_stability` and the loading computer need
  `downflooding_angle_deg`, or `downflooding_not_limiting` with the reason;
  otherwise a curve that meets the criteria is "not evaluated". The areas of
  2.2.1 end at the downflooding angle when it is below 40 degrees.
