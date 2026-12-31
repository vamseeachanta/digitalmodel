- fatigue.scf_library (#6834 follow-up): the Efthymiou T/Y box check
  (`efthymiou_ty_axial`, `efthymiou_ty_ipb`, `efthymiou_ty_opb`) accepts a
  joint exactly on a decimal bound, such as tau 0.2 from t 12.7 / T 63.5,
  whose float ratio is one ulp outside the bound. Values just outside a bound
  are still refused, and the message shows them unrounded.
