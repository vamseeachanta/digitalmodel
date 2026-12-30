- The control systems, foam system, riser results and riser study report builders
  refuse working directory aliases such as `missing/..` before writing files.
- They also refuse a destination whose path passes through a broken link, even when
  the link's target text resolves to an existing directory.
