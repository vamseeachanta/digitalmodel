- geotechnical.pile_load_transfer (#7316): the sand t-z test checks each curve
  point with `pytest.approx`; with the nested list, pytest 8 compared the
  tuples exactly and pytest 9 raises TypeError.
