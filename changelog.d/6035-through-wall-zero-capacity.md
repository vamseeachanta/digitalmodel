- asset_integrity (#6035): a full relative loss has zero burst capacity.
  DNV-RP-F101 Part B returns 0 at d/t = 1, and the B31G / Modified B31G /
  RSTRENG failure-pressure form returns 0 at A/A0 = 1, instead of the small
  positive value the old 0.999 clamp gave. Relative losses up to 0.999 are
  unchanged; partial losses above 0.999 now use the formula as written (e.g.
  DNV d/t = 0.9998: 7.844712 -> 1.570167 psi). RSTRENG re-integrates windows
  near full loss from the wall ligaments, so cancellation cannot round them to
  0 or above it. A single full-depth reading between partial ones is not a
  full-area loss.
