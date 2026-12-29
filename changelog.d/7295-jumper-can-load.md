- riser_database.hybrid_riser_tower_cases (#7295): `jumper_can_load` gives a flexible
  jumper's static load on the tower can from an elastic catenary between the row's end
  positions, and `tower_balance_with_jumpers` adds the jumpers to the tower balance. The
  example includes three of the eight A03 jumpers (Product N Out, Gas and Water) and
  excludes the other five. The three add 421.308 kN to the can load. Base uplift falls
  from 25.659 MN to 25.238 MN and the uplift ratio from 11.316 to 9.677 with the can at
  its initial position, excluding bending stiffness and current.
