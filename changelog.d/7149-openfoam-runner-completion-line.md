- The OpenFOAM runner (#7149) counts a stage as complete only when its log
  holds the line `End` on its own, the layout of the OpenFOAM v2312 logs in
  `docs/reports`. An empty, truncated or unfamiliar log now fails the stage
  even with exit code 0. Exit-code, fatal and divergence messages still take
  precedence.
