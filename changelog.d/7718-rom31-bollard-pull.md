- tug.rom31_bollard_pull (#7718): `bollard_pull_from_brake_power` gives the
  assumed ROM 3.1-99 5.4.4 (p. 159) bollard pull range T_PF = K_PF W_R/1000 for six
  propeller rows and the 500-2000 and 2000-4000 CV bands, with the toolkit
  `BP_FACTOR_T_PER_KW` pull set against it (0.77 to 1.25 of the ROM mid value
  at 1500 and 3000 CV). Outside 500 to 4000 CV the result is not established.
