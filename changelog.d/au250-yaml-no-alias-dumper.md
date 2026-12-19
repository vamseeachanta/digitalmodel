- YAML writers (assetutilities #250, step 2): files written for another program
  use a dumper class without aliases, instead of relying on a global change to
  `yaml.SafeDumper`.
