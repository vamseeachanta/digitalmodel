- asset_integrity.assessment: an `active_leak` or `through_wall_now` stated in `repair_context`
  turns an ACCEPT, MONITOR or RE_RATE verdict into REPAIR, with no re-rated pressure; the screen
  verdict is kept as `decision.screen_verdict` (#5470, PRO-143). In the FFS campaign demo a leak
  on PIPE-03 (RSF 0.812 < RSFa 0.9, RE_RATE) now gives REPAIR, ISO/TS 24817 Type B, class A,
  interval 0 yr. On a verdict other than REPAIR, `inputs_not_used` names each repair-only field
  of `repair_context` (pressure, defect type, service, temperature, repair life, through-wall
  within repair life, axial load) instead of the whole block.
