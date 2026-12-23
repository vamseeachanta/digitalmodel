- naval_architecture.tank_table_compare (#6190 follow-up): a group's equal-basis weight and
  FSM sum each member's own normalised value; each group member's weight is checked and
  named; grouped matches use the same A-relative volume test as one-to-one matches; flag
  limits are inclusive with a roundoff allowance; the command line refuses an output path
  that names an input table or the other output.
- Pass 2 drops a candidate whose lightest possible pair already fails the volume test before
  the eight-candidate cut; on Windows the command line refuses output names ending in a dot
  or a space and compares names without case.
