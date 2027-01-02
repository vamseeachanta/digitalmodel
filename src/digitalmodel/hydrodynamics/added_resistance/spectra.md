# Spectrum normalisation (#9110): band

In [spectra.py](spectra.py), `pm_spectrum` uses `WaveSpectra.pierson_moskowitz`.
The generator rescales the density between the supplied cutoffs so the
trapezoidal integral represents the requested wave variance. The omitted
fraction describes the original spectrum before rescaling. It does not
measure the error in the integrated resistance.

## Continual improvement

Move the declaration into `spectra.py` when the added resistance report
adopts a new reviewed source revision.
