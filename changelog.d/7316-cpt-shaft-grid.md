- geotechnical.pile_axial_uwa05 and pile_axial_fugro05 (#7316): the shaft
  friction is integrated on a uniform 4000-step grid plus the CPT nodes and
  the depth where tau_f changes form (2 D for UWA-05, 4 R* for Fugro-05), not
  on the CPT nodes alone. A two-point profile [0, 21.5] m with L 20 m now
  gives the Fugro-05 shaft as 4482 kN, not 0, and the UWA-05 shaft as its
  closed form, 4128 kN, not 4993 kN.
