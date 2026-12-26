- hydrodynamics rectangular H103 qualification (#2136): `flow_numbers` takes
  optional caller-sourced `reynolds_range` and `kc_range` (`SuppliedFlowRange`)
  and reports whether Re and KC fall inside each inclusive range. A value on an
  edge (rel_tol=1e-9) counts as inside. Overall status stays NOT_EVALUATED;
  no applicability limit is built in.
