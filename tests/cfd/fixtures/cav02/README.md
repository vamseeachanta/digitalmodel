Fixture for `tests/cfd/test_cav02_tall_cavity.py`: OpenFOAM v2606 output of the cav-02 coarse mesh
(`docs/domains/cfd/runs/cav-02-tall-cavity`), iteration 3000.

- `coarse_3000_y0.5_T_U.xy`: mid-height profile on z = 0 (x, T, Ux, Uy, Uz).
- `wallHeatFlux.dat`, `yPlus.dat`: the function-object files, trimmed to the header and the last times.

The measured profiles are not copied here (their licence is not stated); the test reads them from the
OpenFOAM tutorial when it is installed and skips that check otherwise.
