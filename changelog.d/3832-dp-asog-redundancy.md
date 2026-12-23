- marine_ops.dp_asog and dp_capability (#3832): thrusters carry an optional
  redundancy group, `failure_groups` turns those into failure cases for the worst-case
  polar (losing every thruster: no load gives an unlimited level, a scaled load
  alone level 0, and a fixed load is infeasible), `evaluate_asog` rates readings against operator-set green / advisory /
  yellow / red limits with the required action, and `shared_failure_modes` flags
  position references that share a failure mode. No limit values are assumed.
