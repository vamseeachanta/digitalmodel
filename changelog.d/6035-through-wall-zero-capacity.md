- asset_integrity (#6035): a through-wall defect has zero burst capacity.
  DNV-RP-F101 Part B returns 0 at d/t = 1, and the B31G / Modified B31G /
  RSTRENG failure-pressure form returns 0 at A/A0 = 1, instead of the small
  positive value the old 0.999 clamp gave. RSTRENG treats a window whose every
  sample is at full depth as A/A0 = 1 exactly. Partial depths are unchanged;
  a single full-depth reading between partial ones is not a full-area loss.
