- installation.jumper_installation (#5200): **breaking**, the lift dynamic factor
  has no default. Give `daf_liftoff`, or `lift_location` for DNVGL-ST-N001 (2016)
  Table 16-1 at the static hook load. The old 1.10 understated the hook load
  1.23 times at 50 t offshore. Results name the basis of the factor.
- marine_ops.installation (#5200): **breaking**, `LiftRequirement` needs `daf` or
  `lift_location`; the old 1.30 is below Table 16-1 for an offshore lift under
  69 t. `JumperConfig.ddf` (was 1.3) and `CraneSpec.ddf` (was 1.0) have no
  default, and the Go/No-Go evaluation refuses a job without a factor.
- installation.installation_pamphlet (#5200): `daf` or `lift_location` is required;
  the factor is listed per lift item, and an item above the crane SWL reads FAIL.
- GTM demos 3 and 5 use the offshore factor. In demo 5 the 80 m jumper goes from
  GO (0.78) to NO_GO (1.21), so the split is 180 GO and 120 NO_GO of 300, not
  240 and 60. The demo 3 verdicts do not change.
