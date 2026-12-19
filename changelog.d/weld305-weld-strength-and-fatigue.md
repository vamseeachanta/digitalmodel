- weld: `structural.weld_strength` checks fillet and partial-penetration groove
  welds by AWS D1.1 (ASD, LRFD) and the EN 1993-1-8 directional method.
  `fatigue.weld_fatigue_codes` reports EN 1993-1-9 and AWS D1.1 fatigue life
  beside the existing DNV-RP-C203 engine (aceengineer-website #305).
- fatigue: correction that changes results. The `AWS-D1.1:*` records of
  `sn_library` take log a from the published category constants (A 12.913,
  B 12.595, B' 12.301, C 12.159, D 11.858, E 11.557, E' 11.107). The former
  B', E and E' values gave lives 5%, 13% and 56% longer.
