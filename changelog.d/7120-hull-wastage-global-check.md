- hull_wastage_screen module report (#7120), revision E: the CSR hull-girder
  global check worked by hand on a three-member section. At an 8.800 mm lower
  bound every member passes the thickness screen but both moduli fall to 0.800
  of gross (selected 0.9) and the web area to 0.0088 m2 against 0.0095 m2, so the
  global check is RENEW; at 10.300 mm it is ACCEPT. Finding F7 records that a
  full-depth vertical member cannot sit in the neutral-axis zone.
  All values are synthetic inputs and results worked by hand; no vessel or survey data.
