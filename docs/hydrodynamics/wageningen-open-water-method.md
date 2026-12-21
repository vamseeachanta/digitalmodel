# Wageningen open-water and rudder inflow screen

Use this first step of #143 / WRK-1147 for turning-ahead arithmetic from
bollard to zero thrust. Physical validation for a particular propeller and
rudder is **not established**. This does not complete issue #143.

## Reuse and source basis

Inspection of `origin/main` found `propeller_rudder.py` (polynomial evaluation,
actuator disk, bollard limit and drive-off sweep), `propeller_rudder_workflow.py`
(supplied KT/KQ curves), and `added_resistance/propulsion.py` (constant-efficiency
speed loss, not a propeller model). `wageningen.py` reuses `kt_from_poly`.
`WageningenBSeries.polynomial_coefficients()` supplies ascending-power tuples
usable as existing `VesselPropulsion.kt_coeffs` and workflow `kq_coeffs`; existing
force APIs and their assumptions are unchanged.

The polynomial source is M.W.C. Oosterveld and P. van Oossanen (1975),
*Further computer-analyzed data of the Wageningen B-screw series*, International
Shipbuilding Progress 22(251), 251–262, Table 5,
[DOI](https://doi.org/10.3233/ISP-1975-2225102).
The 39 KT and 47 KQ numerical terms were obtained from the public
[MSS transcription](https://github.com/cybergalactic/MSS/blob/ac792a9736e1a2d8c99fa26bb4a03ca7ae03584a/LIBRARY/modeling/utiles/WageningData.txt),
accessed 2026-12-21. Direct comparison of every term with the original paper
scan is **not established**; the original full table was not accessible.
The coefficient data are bundled; evaluation requires no network or new package.

[MIT 2.611 notes, pp. 3–4](https://www.ocw.mit.edu/courses/2-611-marine-power-and-propulsion-fall-2006/a0b75e4570cbaebb07e9862996334217_02propeller_test.pdf)
corroborate the polynomial form, term counts and sectional Reynolds basis
Re = 2 million. No Reynolds or thickness correction is implemented.
[Helma (2020), Table A3](https://doi.org/10.3390/jmse8030211)
provides an independent published numerical comparator and discusses limitations
of the regression, particularly for optimization.

## Equations and scope

For either coefficient, sum `C * J**s * (P/D)**t * (AE/A0)**u * Z**v`.
`J = VA/(n D)`, `T = KT rho n² D⁴`, `Q = KQ rho n² D⁵`,
and shaft power `Pshaft = 2 pi n Q`. KQ is **not** 10 KQ.
Dimensions are SI: m, s, kg, N, N m and W; n is rev/s.

Input guards use a broad regression envelope: integer Z = 2–7,
P/D = 0.5–1.4, AE/A0 = 0.30–1.05. Coverage of every combination inside
that rectangular envelope is **not established**; the tested series is sparse.
J is restricted to zero through the first positive KT root, found by splitting
the cubic at stationary points and bisecting the first crossing. Root endpoint
roundoff up to 1e-12 in J is tolerated. Positive torque is required.
Here “free-running” means zero thrust at a turning shaft. It does not mean
windmilling (zero torque) or a ship's thrust/resistance equilibrium.

With disk area `A = pi D²/4`, axial momentum gives
`Ufar = sqrt(VA² + 2 T/(rho A))` and `Udisk = (VA + Ufar)/2`.
This follows `T = rho A Udisk (Ufar - VA)` under steady, incompressible,
uniform, non-swirling flow; see
[MIT Unified Engineering §11.7.3](https://web.mit.edu/16.unified/www/SPRING/thermodynamics/notes/node86.html).
The calculation uses a rationalized velocity increment to avoid subtractive
cancellation and never divides by VA or J, including at bollard.

`momentum_rudder_inflow` reports `VA + (1+f)(Ufar-VA)/2`, where the caller
must supply `wake_development=f`: zero represents the disk and one the far
wake. This is a uniform velocity **inside** the streamtube, not a rudder-area
average. Intermediate f is an explicit interpolation assumption; distance
calibration is **not established**. Existing finite-distance code corresponds
to `f=x/sqrt(x²+R²)`; a regression test verifies agreement at positive advance.
No new claim is made that this distance law follows from momentum balance.

At bollard, `Udisk=sqrt(T/(2 rho A))`, `Ufar=2 Udisk`.
At zero thrust, both become VA. Engine-off, astern, negative thrust, cavitation,
swirl, hull wake, partial slipstream overlap, rudder feedback and rudder forces
are outside this new screen; their validation is **not established**.

## Arithmetic checks

For B4-70 at P/D=1, collecting source terms by J power gives:

| Coefficient | J⁰ | J¹ | J² | J³ |
|---|---:|---:|---:|---:|
| KT | 0.4547393104 | -0.270352602 | -0.2345217898 | 0.08080069348 |
| KQ | 0.06753840264 | -0.034710738904 | -0.0308676948 | 0.007732114712 |

Table 1. Reduced polynomials used for explicit hand arithmetic in tests.

With rho=1000 kg/m³, n=2 rev/s, D=1 m, f=1:

- Bollard J=0: take the constant terms. T=4000×0.4547393104
  =1818.9572416 N; Q=4000×0.06753840264=270.15361056 N m;
  Ufar=sqrt(8T/(1000 pi))=2.152193434702 m/s.
- J=0.5: KT=0.4547393104−0.135176301−0.05863044745
  +0.010100086685=0.271032648635. KQ=0.06753840264
  −0.017355369452−0.0077169237+0.000966514339=0.043432623827.
  VA=1 m/s; T=1084.13059454 N; Q=173.730495308 N m;
  Ufar=sqrt(1+8T/(1000 pi))=1.939256530027 m/s. Power is 4 pi Q.

Tests pin these values to absolute tolerances 1e-12 for coefficients, 1e-8
for loads/power and 1e-11 m/s for velocity (numerical tolerances only).
Helma Table A3 B4-55, P/D=1.004, J=0.7007 gives KT=0.1823,
KQ=0.03124, efficiency=0.6509; checks use the published rounding precision.
Separate exact momentum balances check disk and far wake at zero and positive
advance. A 101-point sweep checks the B4-70 endpoint J=1.061801100111685.
These establish implementation arithmetic, not measured hydrodynamic accuracy.

Run `python -m pytest tests/hydrodynamics/test_wageningen.py` with `src` on
PYTHONPATH using Python 3.12. No external data is needed by these tests.
