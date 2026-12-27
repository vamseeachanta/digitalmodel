- riser_database.landing_string_bridge (follow-up #7694): the docstring, `MODULAR_BRIDGE_GAPS`
  and tests state the written model's top effective tension with the dry length above mean
  water level, `w_e L + payload + rho_w g A_o min(max(hook_z, 0), L)` (B01 with the hook at
  20 m: 479223.000 N, against the ledger's 476141.536 N). `to_modular_spec` checks every numeric
  input with `digitalmodel.common.validate` and refuses a lower end at or below the seabed and a
  payload clump whose top (half its height above End B, where OrcaFlex centres a line-aligned
  clump) is at or above the sea surface.
