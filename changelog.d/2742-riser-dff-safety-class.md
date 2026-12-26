- `get_riser_dff` takes a DNV-OS-F201 safety class (Low 3.0, Normal 6.0, High 10.0), states the class in its citation note, and refuses a non-positive or non-finite override; the default stays High (10.0) (#2742 item 3).
- riser_fatigue (#2742): with no `dff` given, the DFF is chosen by `safety_class`, and
  `dff_basis` says when the value is the High-class default.
