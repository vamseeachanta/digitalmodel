- YAML writers (assetutilities #250, step 2): files read by OrcaFlex or OrcaWave
  are written by dumpers that never emit anchors or aliases
  (`digitalmodel.common.yaml_dump`), including `OrcaFlexDumper`.
  `asset_integrity.common.saveData` no longer changes `yaml.SafeDumper` for the
  whole program, and the `NonAlias` option of `SaveData.saveDataYaml` in
  `asset_integrity.common.data` and `infrastructure.utils.data` no longer raises
  NameError.
