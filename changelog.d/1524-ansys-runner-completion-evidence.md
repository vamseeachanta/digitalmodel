- ansys.runner (#1524): `COMPLETED` now requires return code zero, a fresh
  nonempty `.out` log whose last `NUMBER OF ERROR MESSAGES ENCOUNTERED` total is
  zero, and no error or licence-failure text in the log or in bounded
  stdout/stderr; each failure carries a `failure_kind`. Discovery also finds
  versioned `ansysNNN` launchers (standard installation and `PATH`), and the
  result records the launcher basename, discovery source and release. The
  `run_ansys` workflow refuses a launcher with no or conflicting release
  evidence before launch (`require_known_release`, default true).
