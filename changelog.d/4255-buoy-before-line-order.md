- solvers.orcaflex.modular_generator.generic_builder (#4255): 6D buoys connected
  to lines stay before `Lines`, the native order: the E03 file saved by OrcaFlex
  11.6b uses the same order. A new test builds the E03 spec and checks the order
  against that file. Loading the generated file in OrcaFlex is not tested (no
  OrcaFlex load test exists for it). No output changes.
