# IEA 15 MW on VolturnUS-S | Coupled wave response and tower loads

**Tower flexibility increased the standard deviation of the fore-aft base moment by 4.3%**, from 63.61 to 66.34 MN m, in one hour of head seas with constant rated thrust. The three free-decay periods differ from published values by 0.15% to 6.06% in magnitude. The first coupled fore-aft frequency is 2.35% high. The largest unresolved effects are short-wave mesh sensitivity, weak radiation damping near the heave excitation minimum and the absence of aerodynamic feedback. The moment statistics have no independent benchmark for this exact case. Screening result. Verify with a qualified engineer before use.

## Verification against Allen et al. (2020)

The reference is [NREL/TP-5000-76773](https://docs.nlr.gov/docs/fy20osti/76773.pdf), Tables 8 and 11 and Figures 17 to 19. Signed difference is 100 × (calculated / published − 1). The decay comparisons use the flexible assembly at zero thrust. Table 11 reports frequencies to 0.001 Hz, so the reciprocal periods have limited precision. Table 8 reports the floating tower design frequency from a free-free model.

| Quantity | Calculated | Published | Difference | Plot |
|---|---:|---:|---:|---|
| Surge period, s | 134.21 | 142.86 | -6.06% | [Release](volturnus/decay-0.svg) |
| Heave period, s | 20.38 | 20.41 | -0.15% | [Release](volturnus/decay-1.svg) |
| Pitch period, s | 28.33 | 27.78 | +2.00% | [Release](volturnus/decay-2.svg) |
| Tower first fore-aft, Hz | 0.50768 | 0.496 | +2.35% | [Mode](volturnus/tower.svg) |
| Surge RAO at 10 s, m/m | 0.32248 | 0.322 | +0.15% | [Surge](volturnus/rao-0.svg) |
| Heave RAO at 10 s, m/m | 0.37799 | 0.371 | +1.88% | [Heave](volturnus/rao-1.svg) |
| Pitch RAO at 10 s, deg/m | 0.26844 | 0.264 | +1.68% | [Pitch](volturnus/rao-2.svg) |

The OpenFAST response amplitude operators (RAOs) are at still water level with 0 degree waves, no AeroDyn and locked turbine degrees of freedom. The table therefore compares the locked tower. The plots also show the flexible solution. Over [30 published points](volturnus/openfast.csv) from 4 to 30 s, the relative errors in the Euclidean norm are **6.65% surge, 9.32% heave and 13.44% pitch**. Each point has equal weight. At 28 s the locked pitch response is 2.288 deg/m against 2.019 deg/m. The 10 s comparison alone misses this peak error. [Both computed curves at the sampled periods](volturnus/rao.csv) are available.

![Pitch RAO for both tower models and the OpenFAST samples](volturnus/rao-2.svg)

## What the coupling changes

A constant horizontal force of 2.45723 MN acts at 150 m above still water. A JONSWAP sea with Hs 6 m, Tp 10 s and peak factor 3.3 drives the system along +x. The two solutions share random phases (NumPy default generator, seed 37), frequency spacing 1/3600 Hz, a 0.02 to 0.50 Hz band and 0.25 s samples. The spectrum is normalized before truncation. Inverse Fourier synthesis gives a periodic steady response. Each statistic uses all 14,400 samples.

| Tower | Mean surge, m | Mean pitch, deg | Mean, MN m | Population SD, MN m | Min, MN m | Max, MN m |
|---|---:|---:|---:|---:|---:|---:|
| Locked | 22.62 | 5.37 | 437.04 | 63.61 | 224.06 | 645.66 |
| Flexible | 22.59 | 5.48 | 446.05 | 66.34 | 225.14 | 665.05 |

At the 15 m base, moment balance includes the 135 m thrust arm, eccentric rotor-nacelle assembly (RNA) weight, gravity acting through pitch and elastic displacement, and the inertia of everything above the cut. Subtracting hull inertia before shifting the moment to the base gives the same observable for both towers. Elastic displacement changes the gravity arm and acceleration changes the inertial reaction. The mean rose 2.1% and the sample maximum rose 3.0%. These extrema describe this realization only.

![First 120 seconds of tower-base moments](volturnus/moment.svg)

## Panel verification

Capytaine solves six radiation problems and one diffraction problem per frequency at 200 m depth, with density 1,025 kg/m³ and gravity 9.81 m/s². The existing hull mesh joins the four circular columns and three rectangular pontoons, removes internal faces, reflects across the xz plane and adds an internal lid. Both meshes displace 20,195 m³ against 20,206 m³ in Table 2. The 101 frequencies include 0.02 to 0.50 Hz, lower points for surge and 0.51 and 0.52 Hz to bracket the tower root.

The table uses raw diagonal added mass A and radiation damping B and head-sea excitation magnitude F per metre of wave amplitude. Translation units are kg, N s/m and N/m. Pitch units are kg m², N m s/rad and N m/m. Mesh change uses the coarse value as denominator. The linked charts show both meshes against WAMIT.

| Motion and frequency | Quantity | 2,394 panels | 5,394 panels | WAMIT interpolated | Fine vs WAMIT | Mesh change |
|---|---|---:|---:|---:|---:|---:|
| Surge 0.007 Hz | [A11](volturnus/bem-0.svg) | 1.2732e7 | 1.2573e7 | 1.2654e7 | -0.64% | -1.25% |
| | [B11](volturnus/bem-1.svg) | 30.93 | 30.58 | 39.75 | -23.07% | -1.14% |
| | [F1](volturnus/bem-2.svg) | 326831 | 325283 | 327170 | -0.58% | -0.47% |
| Heave 0.049 Hz | A33 | 2.8461e7 | 2.7589e7 | 2.7569e7 | +0.07% | -3.06% |
| | B33 | 4361 | 3636 | 5133 | -29.17% | -16.64% |
| | F3 | 344982 | 412659 | 367502 | +12.29% | +19.62% |
| Pitch 0.036 Hz | A55 | 1.2871e10 | 1.2495e10 | 1.2554e10 | -0.47% | -2.92% |
| | B55 | 34365 | 31270 | 33657 | -7.09% | -9.00% |
| | F5 | 2.8122e6 | 2.9077e6 | 2.8760e6 | +1.10% | +3.40% |

With WAMIT length scale 1 m, dimensional multipliers are density for A, density times angular frequency for B, and specific weight for F. Interpolation is linear in frequency on dimensional entries, including real and imaginary parts before taking the magnitude. Surge falls below the first finite row at 0.05 rad/s. Its comparison uses the zero-frequency added mass and zero surge damping and excitation at DC. At the first finite row the B11 difference is only +0.44%. Near the heave minimum, B33 differs by +28.23% at the adjacent 0.30 rad/s row using interpolated Capytaine data. Neither damping comparison establishes accuracy at resonance.

**Mesh convergence is incomplete.** The nominal 4 m and 2 m meshes give the following sample norm differences, 100 × ‖fine − coarse‖ / ‖fine‖. Each cell lists surge, heave and pitch in that order. Excitation retains complex phase.

| Band, Hz | A, % | B, % | F, % |
|---|---|---|---|
| 0.02 through 0.30 | 1.36, 3.18, 3.03 | 1.65, 4.53, 3.42 | 1.06, 2.82, 2.30 |
| Above 0.30 through 0.50 | 2.54, 3.11, 3.00 | 31.26, 872.24, 51.98 | 34.72, 231.08, 46.89 |

Small heave values amplify relative errors in the upper band. At 0.50 Hz the fine mesh maximum radius of 1.83 m exceeds the solver's one-eighth wavelength guide of 0.78 m. Some raw damping entries become negative. For response only, the solver symmetrizes A and B, scales angular velocities by the 51.75 m column radius and clips negative B eigenvalues to zero before transforming back. This prevents energy injection but cannot recover missing resolution. Above 0.30 Hz the contributions to base moment variance are 0.013% locked and 0.039% flexible for this sea. A third, locally refined mesh is needed before using short-wave forces or damping.

![Heave damping at both densities, with the upper band shaded](volturnus/mesh.svg)

## How the open chain works

1. **Boundary element method (BEM).** The [panel driver](../../../scripts/fowt/volturnus_bem.py) calls the existing quasi-static workflow's geometry and Capytaine solvers. First-order pressure supplies complex excitation and frequency-dependent radiation. All six rigid coordinates refer to the tower axis at still water. The WAMIT comparison is independent of the dynamics inputs.
2. **Finite element method (FEM).** The [beam assembly](../../../src/digitalmodel/floating_wind/volturnus_structure.py) uses the workbook tower sections, cubic Hermite bending, consistent mass, thin-wall rotary inertia and an eccentric lumped RNA with rotational inertia. The first two mass-normalized modes in each plane have fixed-base frequencies of 0.3497 and 1.3032 Hz fore-aft and 0.3429 and 1.1129 Hz side-side. The first coupled fore-aft eigenvalue is iterated with frequency-dependent added mass.
3. **Floating frame of reference formulation (FFRF).** The [linearized equations](../../../src/digitalmodel/floating_wind/volturnus_dynamics.py) retain six hull coordinates and four relative elastic coordinates. Rigid and elastic velocity products give reciprocal mass coupling. Gravity couples tilt to lateral deformation. The locked model retains the entire rigid mass and inertia. MoorPy solves line forces during mean equilibrium in surge, heave and pitch. Central differences give the six-axis tangent at each equilibrium. Hull hydrostatics use Capytaine's diagonal terms including weight. Both cases assume 5% extra critical damping per hull coordinate and 1% tower modal damping.
4. **Radiation memory.** Free decay solves the Cummins equation with the 0.52 Hz added mass as an approximation to infinite-frequency mass. The kernel is four times the cosine transform of B in Hz, integrated from zero to 0.52 Hz. The final quarter of 120 s memory has a cosine taper. Implicit average-acceleration Newmark steps of 0.1 s include trapezoidal velocity convolution. The periods are median positive peak spacings with quadratic peak interpolation. A 0.05 s step and 180 s memory change periods by less than 0.006 s. Coarse mesh periods are 134.75, 20.56 and 28.44 s. Coarse coupled bending is 0.50613 Hz.
5. **Forced motion.** For a harmonic convention exp(−iωt), the impedance is K − ω²(M + A) − iω(C + B). Radiation and excitation act on hull rows. Solving the full system transfers wave loads into tower motion and feeds tower inertia back to the hull. Forced motion uses the tabulated frequency-domain solution directly.

## Repeat the calculation

From the repository root with the project dependencies available, replay the saved tables without a panel solve.

```bash
export PYTHONPATH=src
export OPENBLAS_NUM_THREADS=1 OMP_NUM_THREADS=1
python scripts/fowt/verify_volturnus.py docs/domains/floating_wind/volturnus build/volturnus
```

For an independent panel run, use the project's fowt dependencies. Reduce the worker count on smaller machines.

```bash
python scripts/fowt/volturnus_bem.py build/volturnus --workers 10
python scripts/fowt/verify_volturnus.py build/volturnus build/volturnus
python -m pytest -q -o addopts='' tests/floating_wind/test_volturnus_coupled.py \
  tests/marine_ops/fowt_quasi_static/{test_geometry,test_response,test_mooring}.py
```

The [coarse](volturnus/panels-4.csv) and [fine](volturnus/panels-2.csv) tables contain mesh metadata, hydrostatics, frequency in Hz, all 36 entries each of A and B, and six real and six imaginary excitation components in SI units. Row index precedes column index. Coordinate order is surge, sway, heave, roll, pitch, yaw. The verification driver prints comparisons and timings and writes the curves and plots.

### Measured wall times

| Stage | Seconds |
|---|---:|
| Capytaine, 2,394 panels | 68.67 |
| Capytaine, 5,394 panels | 375.66 |
| Assembly, two zero-thrust equilibria and tower root | 0.10 |
| Three releases with plots | 0.40 |
| RAOs with plots | 0.14 |
| Two rated equilibria and sea realizations | 0.06 |
| Coarse and time-step sensitivity runs | 1.60 |

Linux ARM64, Python 3.12, Capytaine 3.0.0, MoorPy 1.3.0, Shapely 2.1.2 and pandas 2.3.3. The BEM times sum a 99-frequency run with ten single-thread workers and two additional tower frequencies with one worker. They exclude first-use Green function tabulation and interpreter startup. The full panel run used locally available NumPy 2.5.5, SciPy 1.18.1 and xarray 2026.9.0. Replay, tests and a four-frequency rerun on both meshes used NumPy 1.26.4, SciPy 1.15.3, xarray 2025.12.0 and Matplotlib 3.10.9. The RAO CSV reproduced at its stored precision.

## What remains unverified

- The current workbook tower and RNA masses are 1,483 and 946 t against 1,263 and 991 t in Table 1. The adopted RNA tensor origin is uncertain. The calculated still-water heave is -0.404 m. Reconcile component revisions and inertia origins before attributing frequency differences to a solver.
- The coupled model is linear about the mean. It omits large rotations, axial-load softening, blade flexibility, rotor gyroscopic loads and aerodynamic control. Compare identical OpenFAST mass and damping inputs first, then add unsteady aerodynamics and a controller and repeat with multiple seeds.
- First-order waves omit mean drift and difference-frequency forcing. Add quadratic transfer functions and check low-frequency surge. Replace tangent mooring with dynamic lines and compare offsets and tensions. Resolve short-wave panels and the high-frequency radiation tail before assessing higher modes.
- The comparisons cover selected diagonal coefficients, excitation magnitudes, decay periods, first fore-aft frequency and rigid RAO magnitudes. Excitation phase, cross terms, side-side and higher modes, decay damping, flexible RAOs and absolute tower loads still need independent checks.

## Independent calculation check

An independent assembly using the closed-form [CALFEM beam2de](https://github.com/CALFEM/calfem-python/blob/master/src/calfem/core.py) bending matrices and the integrated slope mass reproduced the four fixed-base frequencies to the precision shown. A determinant root in the fore-aft plane gave 0.50768 Hz. A velocity-based trapezoidal integration reproduced all three release periods within 0.001 s. These checks share the input data and mooring solver. Independent validation of the absolute tower loads is not established.

The [OpenFAST radiation implementation](https://github.com/OpenFAST/openfast/blob/main/modules/hydrodyn/src/Conv_Radiation.f90) uses a cosine transform of damping. Changing integration variable from rad/s to Hz gives the factor (2/π) × 2π = 4. The average-acceleration parameters are β = 1/4 and γ = 1/2 in the [Newmark method](https://github.com/OpenSees/OpenSees/blob/master/SRC/analysis/integrator/Newmark.cpp). The spectrum uses the [OpenFAST JONSWAP shape](https://github.com/OpenFAST/openfast/blob/main/modules/seastate/src/Waves.f90) with numerical normalization to Hs²/16. Capytaine 3.1.0 modules `post_pro.impedance` and `io.wamit` give the harmonic convention and dimensional scaling.

## Sources and extraction

- Allen et al., [Definition of the UMaine VolturnUS-S Reference Platform](https://docs.nlr.gov/docs/fy20osti/76773.pdf), accessed 2026-12-16. The report digest matches the [source record and data notice](../orcaflex/wind/fowt-volturnus/SOURCES.md). Credit for the reference data goes to DOE/NLR/ALLIANCE. OpenFAST samples come from the blue vector traces of Figures 17 to 19, printed pages 24 and 25. Map each vertex through the labeled grid, invert frequency to period, round periods to the nearest 0.25 s and magnitudes to 0.001. The legend says 1 m while section 3.3 says 2 m for the smaller wave. This ambiguity limits comparisons near resonance.
- IEA Wind TCP Task 37, [IEA-15-240-RWT pinned model](https://github.com/IEAWindSystems/IEA-15-240-RWT/tree/e4993d63de10f165389534461dd544006750fe60). The [basis](../orcaflex/wind/fowt-volturnus/basis.yml) and [generator data](../orcaflex/wind/fowt-volturnus/generator_data.yml) retain the station, mass, thrust, mooring and WAMIT .1 sources. The [extraction record](../orcaflex/wind/fowt-volturnus/GENERATOR_SOURCES.md) dates the workbook and radiation retrieval to 2026-11-12. Both local tables were read on 2026-12-16.
- [WAMIT .3 excitation](https://github.com/IEAWindSystems/IEA-15-240-RWT/blob/e4993d63de10f165389534461dd544006750fe60/OpenFAST/IEA-15-240-RWT-UMaineSemi/HydroData/IEA-15-240-RWT-UMaineSemi.3), accessed 2026-12-16. The [numeric excerpt](volturnus/wamit3.csv) retains columns 1, 3, 6 and 7 at heading zero for the comparator frequencies. The [Apache 2.0 license](../orcaflex/wind/fowt-volturnus/SOURCES.md#reference-input-licence) accompanies the model inputs.
