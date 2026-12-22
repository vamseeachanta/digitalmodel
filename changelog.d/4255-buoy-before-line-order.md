- solvers.orcaflex.modular_generator.generic_builder (#4255): 6D buoys connected
  to lines stay before `Lines`. The E03 file saved by OrcaFlex 11.6b uses the same
  order, so OrcaFlex loads the forward reference. A new test builds the E03 spec
  and checks the order against that file. No output changes.
