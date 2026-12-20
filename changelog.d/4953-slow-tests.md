- tests (nightly and pull request gate): the slowest tests take a fraction of the
  time with the same checks. `common.fast_yaml.compose_all` (new) returns YAML nodes
  through libyaml, and the OrcaFlex input manifest uses it.
