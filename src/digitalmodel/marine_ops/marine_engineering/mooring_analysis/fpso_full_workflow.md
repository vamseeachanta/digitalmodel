# Spectrum normalisation (#9110): band

In [fpso_full_workflow.py](fpso_full_workflow.py),
`FPSOMooringFullWorkflow._wave_spectrum` uses `WaveSpectra.jonswap` on the
default frequency grid for the peak period. The generator rescales the
sampled density to the requested wave variance. The height check uses
the rescaled variance, so it cannot tell how much energy fell outside
the sampled band.

## Continual improvement

Move the declaration into `fpso_full_workflow.py` when the mooring atlas
is republished with updated source digests.
