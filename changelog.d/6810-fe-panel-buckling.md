- structural.fe.panel_buckling (#6810): `assess_panel_buckling` maps FE panel
  membrane stresses (MPa) to the ABS (2024) 3-2-A4 panel check and returns one
  utilisation row per panel and mode; standard, clause and edition come from
  the criteria input, and a panel with no criterion row is NOT_EVALUATED.
