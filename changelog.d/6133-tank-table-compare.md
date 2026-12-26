- naval_architecture.tank_table_compare (#6133): compare the tank tables of two stability
  models. Compartments are matched by centroid in a common frame, one to one or against a
  group of tanks. The report gives % differences in volume, weight and FSM, both as
  reported and at equal permeability and SpGr, lists unmatched and rejected rows, and
  flags partial definitions, un-deducted voids and convention differences. The command
  line writes CSV and Markdown.
