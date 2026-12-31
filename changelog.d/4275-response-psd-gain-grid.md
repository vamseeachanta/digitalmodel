- `calculate_response_psd` interpolates array power gains from the input
  frequencies even when the two grids have the same length. It rejects
  ambiguous input frequencies, invalid gains and nonfinite results (#4275).
