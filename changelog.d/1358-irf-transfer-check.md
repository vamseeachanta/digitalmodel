- motion_forecast.irf (#1358, after-merge read of #7036): `reconstruct_motion_irf`
  checks the discrete transfer of the windowed IRF against the RAO at every wave
  component and raises ValueError above `transfer_tol` (default 0.01 of max|H|),
  catching lightly damped resonances whose IRF has not decayed within the
  sampled half-window `T = round(tau_max / dt) * dt`. It also refuses
  `dt > pi/omega_max`, components at or above `omega_max - pi/T`, a frequency
  step `omega_max/(n_omega - 1) >= pi/T` and malformed `dofs` or
  `phase_reference_location`.
