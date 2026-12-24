- weld: `structural.weld_strength` checks fillet and partial-penetration groove
  welds by AWS D1.1 (ASD, LRFD) and the EN 1993-1-8 directional method. For a
  single fillet the sign of `transverse_kn` picks the loaded throat (positive
  points from the attached plate to the fillet side).
  `fatigue.weld_fatigue_codes` reports EN 1993-1-9 and AWS D1.1 fatigue life
  beside the existing DNV-RP-C203 engine (aceengineer-website #305); it refuses
  a DNV design fatigue factor below 1.
- fatigue: correction that changes results. The `AWS-D1.1:*` records of
  `sn_library` take log a from AASHTO LRFD constants for the same category
  letters, marked assumed: no AWS D1.1 edition was read for them (the held
  D1.1:2010 copy could not be read). The AWS rows of
  `structural.fatigue.StandardSNCurves` and `data/fatigue/sn_curves.yaml` read
  the same records (#5446), so they change too. A in N = A S^-3, S in MPa,
  old -> new: A 10^12.90 (7.943e12) -> 10^12.913 (8.185e12); B 10^12.57
  (3.715e12) -> 10^12.595 (3.936e12); C 10^12.12 (1.318e12) -> 10^12.159
  (1.442e12); D 10^11.85 (7.079e11) -> 10^11.858 (7.211e11); also B' 12.32 ->
  12.301, E 11.61 -> 11.557, E' 11.30 -> 11.107. Former lives relative to the
  new ones: A -2.9%, B -5.6%, B' +4.5%, C -8.6%, D -1.8%, E +13.0%, E' +56.0%.
  Thresholds (ksi x 6.894757, rounded down to 0.1 MPa so that no range above
  the threshold in ksi is read as infinite life): A 165.0 -> 165.4, B 110.0 ->
  110.3, C 69.0 -> 68.9, D 48.3 -> 48.2 MPa; B', E and E' unchanged.
- weld: the table helpers of `fatigue.weld_code_data` raise ValueError for a
  length or thickness that is NaN, infinite or <= 0, and TypeError for a
  boolean or an array. `WeldGeometry`, `WeldLoads` and a supplied
  `en_category` refuse NumPy booleans and arrays as well.
