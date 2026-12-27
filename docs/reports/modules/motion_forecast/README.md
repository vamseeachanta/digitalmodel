# Motion forecast module report

The [module report](index.html) reviews the core of `src/digitalmodel/motion_forecast`
(conventions, models, RAO adapter, reconstruction, governing quantities,
criteria and the rolling decision). It works one synthetic wave component by
hand through a two-period RAO test file to the crane-tip vertical velocity and
the go/no-go lead times, and sweeps the wave amplitude. It covers grid bounds,
finite criteria and endpoint derivatives. Three limitations remain open.

Revision D reviews `wave_source`, the synthetic phased-sea fallback: one bin
carries the variance Hs^2 / 16, worked by hand, and two input faults are fixed
(F12: zero or non-integer component counts; F13: a non-finite heading).

Revision E reviews `wave_forecast`: the predictable-zone width of two equal
components is worked by hand (1000 / g = 101.971621 s for a 1000 m aperture),
and three input faults are fixed (F14: zero frequency bins; F15: a non-finite
mean heading; F16: a NaN aperture or an energetic fraction outside (0, 1]).

Revision F fixes F7: `GridRAO(..., mirror_xz=True)` extends a 0-180 deg RAO
to the port side by the xz-plane sign rule (sway, roll and yaw change sign;
derived here). Hand case: yaw 0.2 at 100 deg at 90 deg gives 0.2 at -80 deg
at 270 deg.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_motion_forecast_module_report.py --output-dir docs/reports/modules/motion_forecast
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_motion_forecast_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.
