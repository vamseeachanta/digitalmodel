- riser_database.drilling_riser_stackups and drilling_riser_bridge (#7293): the B01 row and
  its case spec carry the source current direction (180 deg) and depth profile
  ((0, 1, 0), (100, 1, 0)), read back from the held example. `to_modular_spec` writes a
  non-zero case current with that direction and profile; a profile with a non-zero rotation,
  fewer than two rows or non-increasing depths is refused.
  The row's new numbers and the schema's profile bounds (2 or more rows of 3) are added on purpose.
