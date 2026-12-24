- process_piping.reverse_osmosis (follow-up to #5939): the concentrate-to-permeate
  difference is computed directly as Cf (1 - SP) Qf / (Qf - Qp), and margins
  within roundoff of zero are reported as 0.0, so a zero driving pressure is no
  longer `feasible` with a huge specific flux. The docstring no longer calls
  ideal osmotic pressure an upper bound for strong brines (120 g/kg seawater at
  20 degC is about 4 % above ideal); `feasible` is a positive ideal bulk exit
  margin only.
