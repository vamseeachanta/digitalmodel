- motion_forecast.irf (#1358, after-merge read of #7036): `reconstruct_motion_irf`
  checks the discrete transfer of the windowed IRF against the RAO at every wave
  component and raises ValueError above `transfer_tol` (default 0.01 of each component’s |H|),
  so a lightly damped resonance whose IRF has not decayed within `tau_max` is
  refused instead of returned too low. It also refuses `dt > pi/omega_max`,
  components within `pi/tau_max` of `omega_max`, a frequency step
  `omega_max/(n_omega - 1) >= pi/tau_max` and a malformed `dofs` or
  `phase_reference_location`, before any work.
