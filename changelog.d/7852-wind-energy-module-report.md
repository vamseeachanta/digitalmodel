- `wind_energy.atmosphere.air_density` refuses a NaN, infinite or boolean
  temperature or pressure, and `wind_energy.resource.sector_index` refuses a
  NaN direction in an array (it gave sector 4 of 12). New module report on the
  three physics layers: `docs/reports/modules/wind_energy/` (#7852).
  The capability report inventory counts the new page as one more discovered report.
