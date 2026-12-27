- `cathodic_protection.norsok_m506_co2` (#5789) now requires the keyword
  `co2_fugacity_bar` and finite real inputs. Multiply partial pressure in bar
  by the fugacity coefficient before calling. At 20 °C, 1 bar fugacity, pH 4.6
  and 19 Pa, the rate changes from 0.8258 to 4.7822 mm/y, matching NeqSim Rev. 2.
