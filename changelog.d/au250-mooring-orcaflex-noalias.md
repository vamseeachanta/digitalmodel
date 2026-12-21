- subsea.mooring_analysis (assetutilities#250): `OrcaFlexModelGenerator.generate_model_yml`
  writes with the no-alias `OrcaFlexDumper`, so a repeated object is written in
  full and the OrcaFlex file carries no YAML anchors or aliases.
