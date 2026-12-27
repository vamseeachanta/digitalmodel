- The OpenFOAM runner (#7149) counts a stage as complete only when its log
  holds the line `End` on its own, the layout of the OpenFOAM v2312 logs in
  `docs/reports`, or, for `foamToVTK` only, the line
  `End: <cpu> s, <peak> kB (peak)` that OpenCFD foamToVTK.C prints. An empty,
  truncated or unfamiliar log now fails the stage even with exit code 0. A
  return code that is not a finite whole number (None, NaN, a boolean, complex,
  timedelta or text) and a log that is not text also fail the stage.
  Exit-code, fatal and divergence messages still take precedence.
