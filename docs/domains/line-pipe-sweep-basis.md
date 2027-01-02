# Line pipe sweep basis

The NPS 10 X60 propagation utilisation at 500 m is 1.013151390, above the limit of 1.0. The strategy applies the material factor alpha_U once; the sweep does not apply it again. Using the pressure-containment safety factor 1.138 for propagation would give 1.011373931 instead.

The sweep follows the repository strategy for DNV-OS-F101, October 2013. The clause, equation and table numbers below were checked by the second reader against the official October 2013 PDF (rules.dnv.com). The strategy identifier `DNV-ST-F101` does not establish verification against the 2021 edition.

- alpha_U = 0.96: Section 5 C300, Eq. 5.4 and Table 5-4.
- The medium safety class factor for other limit states is 1.14 (Table 5-3).
- Propagation: D501, Eqs. 5.15 and 5.16, with 15 < D/t2 < 45.

For seamless NPS 10 X60, D = 273.050 mm, t2 = 12.700 mm, SMYS = 415 MPa, alpha_fab = 1, depth = 500 m, rho = 1025 kg/m3 and g = 9.81 m/s2:

- f_y = 0.96 x 415 = 398.4 MPa.
- p_e = 1025 x 9.81 x 500 / 1e6 = 5.027625 MPa.
- D/t2 = 21.5, within 15 < D/t2 < 45.
- p_pr = 35 x 398.4 x (12.7/273.05)^2.5 = 6.505657932 MPa.
- Utilisation = 5.027625 x 1.14 x 1.15 / 6.505657932 = 1.013151390.

Using 1.138 instead of 1.14 gives 1.011373931. Applying alpha_U again to the corrected utilisation gives 1.055366031. Neither is the governing calculation above.

For the NPS 12 worked example at 1500 m, D = 323.850 mm, t = 12.700 mm and SMYS = 448.16 MPa. Collapse uses t1 = 0.875 t and f_y = 430.2336 MPa once, with E = 207000 MPa, nu = 0.3 and ovality = 0.005. Solving the collapse cubic (D402, Eqs. 5.11-5.13) for its smallest positive root and dividing resistance by 1.14 x 1.15 gives utilisation 1.215868024. Bisection on nominal wall gives 13.670 mm at utilisation 1.0. Propagation on t2 gives 4.311862524. The test evaluates these equations independently of the strategy.

## Continual improvement

Confirm the clause numbers again when the strategy moves to the 2021 edition. Keep the independent arithmetic checks when the strategy changes.
