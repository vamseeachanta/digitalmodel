- hydrodynamics.hull_library (#6746): `validate_scaled_mesh` takes a keyword
  `waterline_z` (default 0.0) and measures draft as `waterline_z - z_min`, the
  depth of the lowest vertex below the waterline (a mesh whose lowest vertex is
  at or above the waterline gives a draft <= 0 and fails; follow-up to #6847);
  the docstring states the z = 0 default datum and the -1e-6 outward-normal
  tolerance. A non-`PanelMesh` mesh, a non-real target dimension and a
  non-finite or non-real `waterline_z` raise.
