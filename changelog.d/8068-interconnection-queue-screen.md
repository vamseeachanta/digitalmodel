- economics (#8068, item 3): `interconnection_queue_screen` selects the
  caller's queue records in one ISO and state or county, and returns the count
  and active MW of nearby entries, the median queue-to-agreement duration, the
  withdrawal share of exited and of matched entries, and a headroom flag against
  the caller's `headroom_mw`. No queue data is built in; the source file and
  retrieval date are returned as given, or read "not established".
