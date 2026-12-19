- wind_energy (#5199): a selectable `quantities` cost basis
  (`--cost-basis quantities`, `run(cfg, cost_basis="quantities")`) builds the
  offshore substation from transformer rating and topside and substructure
  mass (NREL ORBIT 1.3.1 `OffshoreSubstationDesign`) and prices port rental
  from the monopile and turbine campaign months. The share of capital cost
  built from quantities rises from 28.9% to 30.5%; capital cost 4,754 USD/kW
  and LCOE 112.4 USD/MWh against 4,447 USD/kW and 107.3 USD/MWh. The default
  `reference` basis and its stored results are unchanged.
