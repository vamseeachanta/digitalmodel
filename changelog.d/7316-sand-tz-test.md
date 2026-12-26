- geotechnical.pile_load_transfer (#7316): the sand t-z test checks each curve
  point in turn; `pytest.approx` raised TypeError on the nested list, so the
  2.54 mm peak was never asserted.
