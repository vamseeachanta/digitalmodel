# Line pipe sweep basis correction

The corrected NPS 10 X60 propagation utilisation is 1.013151390, above the limit of 1.0. Main applies the material factor correctly; the sweep applied it twice. The former expectation 1.011373931 also used the pressure-containment safety factor for propagation.

Basis: DNV-OS-F101, October 2013, Section 5 C300, Eq. 5.4 and Table 5-4 (alpha_U = 0.96); Table 5-3 (medium safety class, other limit states: 1.14); D501, Eqs. 5.15 and 5.16 (propagation). This is the edition checked by the strategy; the API identifier DNV-ST-F101 does not establish verification of the 2021 edition.

For seamless NPS 10 X60, D = 273.050 mm, t2 = 12.700 mm, SMYS = 415 MPa, alpha_fab = 1, depth = 500 m, rho = 1025 kg/m3 and g = 9.81 m/s2:

- f_y = 0.96 x 415 = 398.4 MPa.
- p_e = 1025 x 9.81 x 500 / 1e6 = 5.027625 MPa.
- D/t2 = 21.5, within 15 < D/t2 < 45.
- p_pr = 35 x 398.4 x (12.7/273.05)^2.5 = 6.505657932 MPa.
- Utilisation = 5.027625 x 1.14 x 1.15 / 6.505657932 = 1.013151390.

Using 1.138 instead of 1.14 gives 1.011373931. Applying alpha_U again to the corrected utilisation gives 1.055366031. Neither is the governing calculation above.

For the NPS 12 worked example at 1500 m, D = 323.850 mm, t = 12.700 mm and SMYS = 448.16 MPa. Collapse uses t1 = 0.875 t and f_y = 430.2336 MPa once, with E = 207000 MPa, nu = 0.3 and ovality = 0.005. Solving the D402 cubic (Eqs. 5.11-5.13) for its smallest positive root and dividing resistance by 1.14 x 1.15 gives utilisation 1.215868024. Bisection on nominal wall gives 13.670 mm at utilisation 1.0. Propagation on t2 gives 4.311862524. The test evaluates these equations independently of the strategy.

The sweep exporter and its test are the only article-related additions in this PR relative to main; no article page is included. This note corrects the numerical basis for downstream article generation.
