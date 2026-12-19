- corrosion_allowance (#5003): corrosion allowance and remaining life for
  carbon-steel pipelines, risers, structures and mooring chain. Allowance rules
  across DNV-OS-F101, DNV-RP-B401, DNV-OS-J101, NORSOK M-001, API RP 1111 and
  ASME B31.4 / B31.8, a reference-case spread (12 in, 12.700 mm wall, 25 years,
  splash zone and submerged), API 570 remaining life and API 579 FCA built on
  `asset_integrity.inspection_planning`, and a CSV lookup by zone, service and
  design life (`docs/domains/corrosion/`). Each code value carries its clause
  and a `confirmed` or `to verify` status.
