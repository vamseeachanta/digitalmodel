- riser_database.get_riser_dff and riser_fatigue (#2742): the DNV-OS-F201 DFF is chosen by
  `safety_class` (Low 3.0, Normal 6.0, High 10.0). Without a class the value stays 10.0, and
  the citation note and `dff_basis` now say that it is the High-class value.
