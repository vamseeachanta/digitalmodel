- floating_wind.member_relative_drag (#7307): `member_relative_drag_load` gives the surge
  force and pitch moment of the HydroDyn member drag with the relative velocity
  `U(z) - (u + q z)`, beside the diagonal-damping values for the same motion. On the OC3
  spar at u = 0.5 m/s and q = 0.01 rad/s in still water the coupled force is +22.498 kN,
  against -84.931 kN from the diagonal damping. Checked against closed-form column
  integrals and an independent midpoint sum; the OrcaFlex specs still write the diagonal form.
