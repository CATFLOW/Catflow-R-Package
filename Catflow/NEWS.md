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

## Input validation and robustness (no change of the geometry values)

- `make.geometry` now validates its input: `xsi`/`eta` must span the full
  interval [0, 1] (first value 0 = lower boundary, last value 1 = slope
  surface, tolerance 1e-6), be strictly increasing and contain at least 3
  values (CATFLOW minimum grid). Invalid input stops with an explicit error
  message instead of silently producing a wrong grid.
- Internal robustness of the metric-coefficient derivatives: the chain-rule
  factor of the second derivatives `dyb2de2`/`dyd2de2` is now written
  explicitly (no numerical effect while the side splines are piecewise
  linear), the second x-derivatives `dxb2de2`/`dxd2de2` are stated explicitly
  instead of implicit `0 * eta` terms, and `cspe` builds the cubic Hermite
  polynomial with exact end slopes when the two end slopes differ (previously
  an inconsistent piecewise-linear blend); the historical straight-line
  construction is kept bit-identical when both end slopes equal the secant
  slope.
- `make.geometry` returns its result invisibly as documented and reports body
  errors with their original message: a leftover `on.exit(return(res))`
  masked body errors with "object 'res' not found" and overrode the
  invisibility.
