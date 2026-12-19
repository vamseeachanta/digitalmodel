- bemrosetta (#4979, AQ-09): `validate_mesh` reports a mesh as invalid, with
  the reason in `errors`, when it has no panels, nonfinite vertices, zero-area
  panels, inconsistent or inward normals, or stored normals against the panel
  winding. It always reported valid. `bemrosetta validate-mesh` exits 1 for
  such a mesh.
