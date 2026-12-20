- tests (#5109): every test module starts from the matplotlib defaults, and the
  log redaction that the model sanitiser installs no longer outlives its tests,
  so charts and logged tracebacks do not depend on which tests ran before.
