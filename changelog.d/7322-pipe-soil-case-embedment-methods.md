- geotechnical.pipe_soil_inputs (#7322): `case_embedment(method=...)` adds the
  touchdown as-laid embedment (`touchdown_embedment`, from the pipe's caller-given
  bending stiffness and lay tension) and undrained method 1
  (`static_embedment_method1`) to a neutral pipe-soil case. `pipe_soil_case_matrix`
  adds them as `embedment_touchdown` and `embedment_method1` when
  `embedment_methods` names them. A pipe without stiffness or tension, a tension
  below the lay-factor minimum, and method 1 on sand are `not established`.
