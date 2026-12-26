- riser_database.drilling_riser_bridge (#7293): `to_modular_spec` writes the case wave as
  one regular train ('Wave 1': type, height, period, heading), so a matrix wave height
  reaches the generated model; a non-zero current is refused because the case holds no
  current direction or profile. The source stream-function order (5) is not carried.
