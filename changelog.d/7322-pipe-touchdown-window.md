- geotechnical.pipe_embedment (#7322, follow-up to #7464): `touchdown_embedment`
  computes the as-laid root when the lay factor is at least 1 at the static
  embedment but below 1 at the method limit (soft-clay worked case: lay tension
  between 722.7 kN and 1028.4 kN; 875.538 kN now gives z = 0.060955 m and
  k_lay = 1.0288 instead of a refusal). It refuses a factor below 1 only at the
  static embedment. `touchdown_embedment` and `touchdown_lay_factor` check every
  input with `digitalmodel.common.validate`, so booleans, NumPy booleans, text
  and other non-real values are refused, naming the input.
