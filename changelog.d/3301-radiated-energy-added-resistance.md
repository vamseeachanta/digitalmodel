- hydrodynamics.added_resistance (#3301): `radiated_energy_resistance` gives the
  Gerritsma-Beukelman mean added resistance in a regular wave from supplied
  sectional damping, added mass and relative velocities; beam and following
  seas are refused. `relative_vertical_velocity` takes a required `speed_m_s`
  and adds the forward-speed pitch term. Inputs of the energy functions are
  checked with `digitalmodel.common.validate`.
