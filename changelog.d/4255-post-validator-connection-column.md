- solvers.orcaflex.modular_generator.post_validator (#4255): a tabular line-end
  connection is read from the column named exactly `Connection`, wherever it sits
  in the header; tables without that column (coordinates only, mid-line
  connections) are ignored. A list or mapping given as a connection target is
  reported by its type, line and end instead of printing the whole value.
