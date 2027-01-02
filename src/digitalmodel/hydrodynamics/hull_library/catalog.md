# Spectrum normalisation (#9110): band

In [catalog.py](catalog.py), `HullCatalog._generate_spectrum` uses
`WaveSpectra.generate_spectrum` for both motion and acceleration calculations.
The generator rescales the wave density on the response grid to the requested
wave variance. The subsequent coverage check measures how much of that
variance lies outside the available RAO frequencies.

## Continual improvement

Move the declaration into `catalog.py` when the hull library report adopts
a new reviewed source revision.
