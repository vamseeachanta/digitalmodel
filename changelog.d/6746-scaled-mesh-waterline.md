- hydrodynamics.hull_library (#6746): `validate_scaled_mesh` takes a keyword
  `waterline_z` (default 0.0) and measures draft as `abs(z_min - waterline_z)`;
  the docstring states the z = 0 default datum and the -1e-6 outward-normal
  tolerance. A non-`PanelMesh` mesh, a non-real target dimension and a
  non-finite or non-real `waterline_z` raise.
