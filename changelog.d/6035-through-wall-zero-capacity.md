- asset_integrity (#6035) now gives zero burst pressure for a through-wall
  DNV-RP-F101 Part B defect (d/t = 1) or an RSTRENG window with complete
  area loss (A/A0 = 1). Both methods use the remaining wall near full loss
  and no longer cap the loss ratio at 0.999. RSTRENG sums each window from
  its own start to preserve short intervals. A single full-depth reading
  between partial readings still leaves a positive remaining area.
