# Hydrodynamics and Wave Mechanics — Literature Survey

> WRK-5067 (issue #207). Companion: `hydrodynamics-method-selection.md`.
> Scope: wave spectra, wave kinematics, wave loading (Morison, diffraction), RAO and ship motions, hull resistance.

## 1. References

| ID | Reference | Used for |
|----|-----------|----------|
| R1 | Faltinsen, O.M. (1990). *Sea Loads on Ships and Offshore Structures*. Cambridge University Press. | Strip theory, diffraction, Morison regime limits, slender-body loads |
| R2 | Chakrabarti, S.K. (1987). *Hydrodynamics of Offshore Structures*. Computational Mechanics Publications. | Morison coefficients, wave theory ranges, diffraction (MacCamy-Fuchs) |
| R3 | DNV-RP-C205 (2010). *Environmental Conditions and Environmental Loads*. DNV. | Spectra (Sec. 3.5), wave kinematics (Sec. 3.2–3.4), Morison loads (Sec. 6), diffraction limits |
| R4 | OCIMF (1994). *Prediction of Wind and Current Loads on VLCCs*, 2nd ed. | Wind and current coefficients for moored tankers |
| R5 | Holtrop, J. and Mennen, G.G.J. (1982). An approximate power prediction method. *International Shipbuilding Progress* 29(335). | Hull resistance regression |
| R6 | Holtrop, J. (1984). A statistical re-analysis of resistance and propulsion data. *International Shipbuilding Progress* 31(363). | Revised resistance regression |
| R7 | ITTC Recommended Procedures 7.5-02-02-01 (resistance test) and 7.5-02-03-01.4 (1978 performance prediction). | Model-ship extrapolation, form factor, correlation allowance |
| R8 | Dean, R.G. and Dalrymple, R.A. (1991). *Water Wave Mechanics for Engineers and Scientists*. World Scientific. | Airy theory, dispersion, wave theory applicability chart |
| R9 | Morison, J.R., O'Brien, M.P., Johnson, J.W., Schaaf, S.A. (1950). The force exerted by surface waves on piles. *Petroleum Transactions AIME* 189. | Morison equation |
| R10 | MacCamy, R.C. and Fuchs, R.A. (1954). Wave forces on piles: a diffraction theory. Beach Erosion Board Tech. Memo 69. | Linear diffraction of a vertical cylinder |
| R11 | Hasselmann, K. et al. (1973). Measurements of wind-wave growth and swell decay during JONSWAP. *Deutsche Hydrographische Zeitschrift* A8(12). | JONSWAP spectrum |
| R12 | Pierson, W.J. and Moskowitz, L. (1964). A proposed spectral form for fully developed wind seas. *J. Geophysical Research* 69(24). | Pierson-Moskowitz spectrum |
| R13 | Salvesen, N., Tuck, E.O., Faltinsen, O. (1970). Ship motions and sea loads. *Trans. SNAME* 78. | Strip theory (STF) |
| R14 | Wheeler, J.D. (1970). Method for calculating forces produced by irregular waves. *J. Petroleum Technology* 22(3). | Kinematic stretching |
| R15 | Newman, J.N. (1977). *Marine Hydrodynamics*. MIT Press. | Potential-flow and added-mass theory |
| R16 | Fenton, J.D. (1990). Nonlinear wave theories. In *The Sea*, vol. 9. | Stokes, stream-function and cnoidal theories |

Bibliographic details were entered from the authors' knowledge of the works; page and clause numbers were not re-checked against the source texts in this pass, and DNV clause numbers follow the 2010 edition cited in the repository code.

## 2. Wave spectra

Parameters: Hs significant wave height (m), Tp peak period (s), ωp = 2π/Tp (rad/s), γ peakedness (–), mn = ∫ωⁿS(ω)dω.

| Model | Form | Applicability | Source |
|-------|------|---------------|--------|
| Pierson-Moskowitz | S = α g² ω⁻⁵ exp[−1.25(ωp/ω)⁴] | Fully developed wind sea, one-parameter family in Hs and Tp | R12, R3 Sec. 3.5 |
| Bretschneider | Two-parameter PM form in Hs and Tp | Open-ocean sea states | R3 |
| JONSWAP | PM × γ^exp[−(ω−ωp)²/(2σ²ωp²)], σ = 0.07 (ω ≤ ωp), 0.09 above | Fetch-limited seas; γ = 3.3 mean; DNV-RP-C205 gives γ as a function of Tp/√Hs | R11, R3 Sec. 3.5 |

Relations: Hs = 4√m0; Tz = 2π√(m0/m2). Rayleigh amplitude statistics assume a narrow-band Gaussian process (R1).

## 3. Wave kinematics and theory range

- Dispersion (finite depth): ω² = g k tanh(kh) (R8).
- Airy (linear): valid for small steepness H/λ and small Ursell number; Wheeler stretching (R14) extends kinematics to the instantaneous surface.
- Stokes 2nd/5th order: steep waves in intermediate to deep water (R16).
- Stream function / cnoidal: high waves in shallow water, large Ursell number (R3 Sec. 3.2, R16).
- Depth-limited breaking, H ≈ 0.78 h (McCowan); maximum single wave Hmax ≈ 1.86 Hs for about 1000 waves (R3).

## 4. Wave loading

### 4.1 Morison equation (R9, R3 Sec. 6)

dF = ½ρ C_D D |u| u + ρ C_M (πD²/4) u̇ per unit length of a slender member.

- C_D, C_M depend on Reynolds number, Keulegan-Carpenter number KC = u_max T / D, and roughness (R2, R3).
- Applicability: D/λ < about 0.2 (R1, R3). Above this, diffraction is not negligible.

### 4.2 Diffraction

- Linear diffraction for a vertical circular cylinder (R10) gives a closed-form inertia force that reduces the C_M of 2.0 as D/λ grows.
- General bodies need panel-method diffraction/radiation (R1, R15).

### 4.3 Wind and current

OCIMF coefficients (R4) apply to tankers; the DNV-RP-C205 current-drag model applies to circular members.

## 5. RAO and ship motions

- Linear response: S_R(ω) = |H(ω)|² S(ω); response moments mn = ∫ωⁿ S_R dω (R1).
- Strip theory (R13) for slender ships at moderate speed; panel diffraction for large-volume or bluff bodies.
- Roll depends on viscous damping, which potential flow does not give.

## 6. Hull resistance

- Holtrop-Mennen (R5, R6): R_T = R_F(1+k1) + R_APP + R_W + R_B + R_TR + R_A, a regression on model-test data. Valid within the parameter ranges (Fn, Cp, L/B, B/T) of the original data set.
- ITTC 1978 (R7): R_F from the ITTC-57 line, form factor from the low-speed test, correlation allowance C_A.

## 7. Gaps and limitations

- Plots (spectra, loading) are not committed with this study; the worked examples are pinned numerically in `tests/hydrodynamics/test_wave_mechanics_study_examples.py`.
- Stokes 5th order and stream-function kinematics are not implemented in the repository; only Airy with Wheeler stretching is. Their accuracy against R16 is not established.
- Holtrop-Mennen reproduces the numerical example of R5 ([check](../naval_architecture/holtrop-reference-qualification.md)). Agreement with published model-test data for a specific hull is not established.
