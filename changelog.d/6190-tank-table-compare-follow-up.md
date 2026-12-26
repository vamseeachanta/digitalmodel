- naval_architecture.tank_table_compare (#6190 follow-up): a group's equal-basis weight and
  FSM sum each member's own normalised value; each group member's weight is checked and
  named; grouped matches use the same A-relative volume test as one-to-one matches; flag
  limits are inclusive with a roundoff allowance; the command line refuses an output path
  that names an input table or the other output.
- Pass 2 drops a candidate whose lightest possible pair already exceeds the upper volume
  limit before the eight-candidate cut (a pair below the lower limit can still grow, so it
  is kept); on Windows the command line refuses output names ending in a dot or a space,
  names with a file stream (`same.out::$DATA`) or a `\\?\` or `\\.\` prefix, and
  compares names without case. If the Markdown output still turns out to be the CSV file
  once the CSV exists, the command stops with code 2 before overwriting it.
- A row whose gross volume (net volume / permeability) overflows to inf is rejected with
  its reason instead of matched; a NaN volume error or equal-basis difference never counts
  as within a limit.
