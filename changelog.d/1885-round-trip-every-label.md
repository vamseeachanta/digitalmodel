- artificial_lift: a field-health test runs all 20 dynacard labels at seeds 0, 7 and 42
  through the production round trip and checks each label and its health status. No
  failure or critical label is downgraded on main; 16 of 60 label misses and 8 warning
  to normal downgrades are recorded as strict expected failures (#1885).
