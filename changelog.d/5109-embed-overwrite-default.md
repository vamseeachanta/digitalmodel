- engine (#5109): `engine(embed=True)` accepts an in-memory configuration without
  `default.config.overwrite.output`; a missing value means no overwrite. It raised
  `KeyError: 'config'` with `assetutilities` v0.2.1.
