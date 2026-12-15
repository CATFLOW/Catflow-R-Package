# Catflow 0.999

## Bug fixes

- `make.geometry`: the metric coefficients written to the CATFLOW geometry file
  were wrong for slope types 2 ("cake shape") and 3 (spline approximation of the
  lower boundary). The side derivatives `dybde`/`dydde` returned 1 instead of
  the actual layer thickness, so the metric coefficient `f_eta` was too small
  by the thickness (in metres) and the generated grid was not orthogonal. For
  slope type 2, the coordinate function `xa` of the lower boundary was not
  scaled to the slope length, which displaced the lower boundary and distorted
  the interior grid. Verified by grid orthogonality, metric-vs-node-spacing and
  lower-boundary checks (see the CATFLOW repository, work/verify_make_geometry.R).
- `make.geometry`: documentation clarified - the relative coordinates `xsi` and
  `eta` must span [0, 1] (first value 0 = lower boundary, last value 1 = slope
  surface), and `htyp`/`numh` are function arguments, not entries of
  `slope.list`.
