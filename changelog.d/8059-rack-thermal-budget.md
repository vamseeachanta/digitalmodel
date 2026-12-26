- thermal.rack_thermal_budget (#8059): `rack_thermal_budget` splits rack heat between a
  direct-to-chip liquid loop and room air, gives coolant dT and return temperature
  (NIST water rows 10 to 60 degC), required CFM from standard air (1.08 rule derived),
  Herrlin RTI recirculation and bypass flags, ASHRAE TC 9.9 W and A classes, and the
  lumped-capacitance time to a trip temperature on loss of liquid cooling.
