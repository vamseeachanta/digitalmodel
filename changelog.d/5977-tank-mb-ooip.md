- marine_ops.reservoir (#5977): `MaterialBalance.tank_material_balance` takes
  `initial_oil_fvf` (Boi) and `water_fvf` (Bw) and gives the undersaturated
  Havlena-Odeh OOIP, N = (Np Bo + Wp Bw) / (Eo + Efw) with Eo = Bo - Boi and
  Efw = Boi (cw Swi + cf) / (1 - Swi) dp. Produced gas within Np Rs adds nothing
  (it is solution gas). It warns and gives no OOIP without Boi, for gas above
  Np Rs, for water without Bw, and for NaN or missing rates. An explicit zero
  rock compressibility is kept; 3e-6 1/psi applies only when it is None.
