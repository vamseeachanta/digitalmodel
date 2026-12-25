- geotechnical.pipe_embedment (#7322): `touchdown_embedment` adds the touchdown
  load concentration k_lay = 0.6 + 0.4 (EI k / T0^2)^0.25 to the static embedment
  and solves Qv(z) = k_lay(z) W; it refuses a lay tension not above
  (3 sqrt(EI) W)^(2/3) and a factor below 1 (DNV-RP-F114 form, clause locator
  not established).
