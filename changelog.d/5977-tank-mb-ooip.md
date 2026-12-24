- marine_ops.reservoir (#5977): `MaterialBalance.tank_material_balance` takes
  `initial_oil_fvf` (Boi) and `water_fvf` (Bw) and gives the undersaturated
  Havlena-Odeh OOIP, N = (Np Bo + Wp Bw) / (Eo + Efw) with Eo = Bo - Boi and
  Efw = Boi (cw Swi + cf) / (1 - Swi) dp. Produced gas within Np Rs adds nothing
  (it is solution gas). It warns and gives no OOIP without Boi, for gas above
  Np Rs at any time (checked at each production record and at the peak of
  Gp - Np Rs inside each interval, with straight-line rates; not only in the
  final totals), for water without Bw, and for NaN or missing rates. It also warns and
  gives no OOIP when the initial pressure, the current pressure or a pressure
  recorded on any calendar day from the first to the last production day
  (a missing recorded pressure counts as below) is below either supplied bubble point
  (`pvt.bubble_point`, `fluids.bubble_point_pressure`), or when
  `gas_saturation` is above 1e-9 (a round-off margin), since free gas is
  outside this balance. It gives no OOIP for production from more than one
  well ID, because the cumulatives are not summed per well. An explicit zero
  rock compressibility is kept; 3e-6 1/psi applies only when it is None.
- marine_ops.reservoir: `calculate_cumulative_production` keeps fractions of a
  day (elapsed seconds / 86,400); before, `.dt.days` truncated a 36-hour
  history to 1 day.
