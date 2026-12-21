- Pull-request gate speed (#5108): the slowest tests of the gate do less repeated
  work, with byte-identical results. `wind_energy.farm_table` keeps its last tables and
  returns read-only arrays; `morison_pile_load`, `UnitWaveLoads`, the Everitt-Jennings
  march and `kramers_kronig_added_mass` work on whole arrays; `MonolithicExtractor` and
  `GeneratedModelExtractor` read YAML through libyaml; `historical_provenance` reads the
  blobs of a snapshot through one Git process.
