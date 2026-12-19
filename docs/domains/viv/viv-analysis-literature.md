# VIV analysis: literature register

Issue 204 (WRK-5063). Companion to `viv-analysis-method-selection.md`.
Scope: vortex-induced vibration (VIV) screening, response prediction, fatigue damage
and suppression for risers, pipelines and tubular members. Editions and clause numbers
are stated as recalled from the publications and are not re-verified against the
documents; the repository implementation cites the clauses it uses in its docstrings.

## References

| # | Reference | Relevance |
|---|-----------|-----------|
| 1 | DNV-RP-F105, Free spanning pipelines | Screening, response model (in-line and cross-flow amplitude versus reduced velocity), fatigue of free spans |
| 2 | DNV-RP-C205, Environmental conditions and environmental loads | Strouhal number, lift and drag on circular cylinders, VIV lock-in, added mass |
| 3 | DNV-RP-C203, Fatigue design of offshore steel structures | S-N curves and thickness effect used for VIV damage |
| 4 | DNV-RP-F204, Riser fatigue | Riser VIV fatigue philosophy, load-case and damage-combination guidance |
| 5 | Blevins, R.D., Flow-Induced Vibration, 2nd ed., Van Nostrand Reinhold, 1990 | Strouhal, lock-in, mass-damping parameter, closed-form beam and cable modes |
| 6 | Vandiver, J.K., "Drag coefficients of long flexible cylinders", OTC 4490, 1983 | Mass-damping, in-line drag amplification under VIV |
| 7 | Vandiver, J.K., "Predicting lock-in on flexible cylinders in sheared flow", Proc. OTC, 1993; Vandiver, J.K., Allen, D. and Li, L., "The occurrence of lock-in under highly sheared conditions", J. Fluids and Structures 10, 1996 | Basis of the SHEAR7 power-in region and lock-in criteria |
| 8 | Vandiver, J.K., Jaiswal, V. and Jhingran, V., "Insights on vortex-induced, traveling waves on long risers", J. Fluids and Structures 25, 2009 | Traveling-wave response of long risers, damping |
| 9 | Vandiver, J.K., "SHEAR7 Program Theoretical Manual", MIT, current version | Mode-by-mode modal superposition, power-in and power-out regions |
| 10 | Sarpkaya, T., "A critical review of the intrinsic nature of vortex-induced vibrations", J. Fluids and Structures 19, 2004 | State of knowledge, amplitude versus mass-damping, scatter |
| 11 | Williamson, C.H.K. and Govardhan, R., "Vortex-induced vibrations", Annual Review of Fluid Mechanics 36, 2004 | Response branches, mass ratio, Griffin plot |
| 12 | Triantafyllou, M.S. et al., "Vortex-induced vibrations of slender structures in shear flow" and related work on VIVA, MIT | Basis of VIVA; time-sharing and modal analysis for long flexible cylinders |
| 13 | Facchinetti, M.L., de Langre, E. and Biolley, F., "Coupling of structure and wake oscillators in vortex-induced vibrations", J. Fluids and Structures 19, 2004 | Wake-oscillator model with acceleration coupling |
| 14 | Hartlen, R.T. and Currie, I.G., "Lift-oscillator model of vortex-induced vibration", J. Eng. Mech. Div. ASCE 96, 1970 | Origin of wake-oscillator models |
| 15 | Griffin, O.M. and Ramberg, S.E., "The vortex-street wakes of vibrating cylinders", J. Fluid Mech. 66, 1974 | Lock-in and wake response |
| 16 | Zdravkovich, M.M., "Flow Around Circular Cylinders", vols 1-2, Oxford University Press, 1997/2003 | Strouhal-Reynolds relation, suppression devices |
| 17 | Allen, D.W. and Henning, D.L., "Vortex-induced vibration current tank tests of two scaled riser models" and related OTC papers | Strake performance, drag amplification |

Table 1. Reference register. The first ten rows cover the primary and corroborating
sources named in the issue; DNV documents are cited without edition year because the
repository transcription does not record one for every clause.

## Key formulae

| Quantity | Formula | Source | Applicability |
|----------|---------|--------|---------------|
| Shedding frequency | f_s = St U / D | refs 2, 5 | St about 0.2 for 3e2 < Re < 2e5; the repository tabulates St per Reynolds regime |
| Reduced velocity | V_r = U / (f_n D) | refs 1, 5 | f_n is the natural frequency of the mode considered, in still water with added mass |
| Mass ratio | m* = m_e / (rho pi D^2 / 4) | refs 10, 11 | m_e includes contents and added mass for the stated convention |
| Stability parameter | K_s = 4 pi m_e zeta_T / (rho D^2) | ref 1 | zeta_T is the total modal damping ratio |
| Cross-flow lock-in | about 4 < V_r < 8 | refs 2, 5, 15 | Low mass-damping; the range widens with low m* |
| Cross-flow amplitude (F105) | A_CF/D = f(V_r, K_s, alpha, KC) piecewise linear, peak 0.9 R_k at current-dominated flow | ref 1 Sec. 4.4 | Free spans, single mode, onset reduced by seabed proximity |
| In-line amplitude (F105) | A_IL/D piecewise in V_r, peak A_1 = max(0.18 (1 - K_s/1.2), A_2), lower plateau A_2 = max(0.13 (1 - K_s/1.8), 0) | ref 1 Sec. 4.3 | Free spans; response is zero only for K_s >= 1.8 |
| Miner damage | D = sum n_i / N_i | ref 3 | N_i from the S-N curve at the stress range S_i |
| Stress range from amplitude | S = 2 E (D/2) (A) (n pi / L)^2 for pinned-pinned mode n | ref 5 | Single mode, constant curvature amplitude, screening level |

Table 2. Key formulae with source and applicability range. The F105 coefficients above
are those implemented in `digitalmodel.subsea.pipeline.free_span.span_viv_response`.

## Synthesis

1. The F105 model is a single-mode, amplitude-versus-reduced-velocity response model.
   It is calibrated for free-spanning pipelines and short, taut or simply supported
   tubulars (refs 1, 4).
2. Long flexible risers in sheared current excite many modes at once. Lock-in is
   limited to a power-in region where the local shedding frequency matches the modal
   frequency, and the response is damped by power-out regions (refs 7, 9, 12).
   A single-mode model does not represent this behaviour.
3. Wake-oscillator models reproduce lock-in and the amplitude-mass-damping trend
   qualitatively but require empirical coefficients for each geometry and Reynolds
   range (refs 13, 14). Their predictions are not established as design values.
4. Suppression by helical strakes or fairings reduces cross-flow response but strakes
   increase drag; the penalty depends on strake height and pitch (refs 16, 17).
   Suppression effectiveness is not established by this repository, because no
   strake test data are held.
5. Computational fluid dynamics gives the lift and added-mass coefficients that feed
   the empirical models. It is not used for riser-length fatigue prediction because
   cost scales with length and Reynolds number.

## Gaps

- No SHEAR7 or VIVA numerical result is held; both are licensed programs and are not
  installed. Agreement with them is not established.
- The repository S-N implementation validates a wiki citation page that is absent in
  a plain checkout, so `VIVFatigueCalculator` damage calls fail there; the free-span
  facade uses its own bilinear S-N module and runs.
- Multi-mode riser response (power-in region logic) is not implemented.
