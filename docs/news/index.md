# Changelog

## denhotspots (development version)

- [`knox_test()`](https://fdzul.github.io/denhotspots/reference/knox_test.md)
  measures the distances in EPSG:6372 (Mexico ITRF2008 / LCC) by default
  (`crs = 6372`), with an error below 1 % in Mexico; the articles,
  [`transmission_chains_map()`](https://fdzul.github.io/denhotspots/reference/transmission_chains_map.md)
  and
  [`space_time_link_map()`](https://fdzul.github.io/denhotspots/reference/space_time_link_map.md)
  use it instead of `"+proj=eqc"`, which lengthens the distances up to 7
  % at the latitude of Guadalajara.
  [`knox_test()`](https://fdzul.github.io/denhotspots/reference/knox_test.md)
  also returns the `crs` it used.
- [`knox_test()`](https://fdzul.github.io/denhotspots/reference/knox_test.md)
  now computes the Knox test itself (with a spatial index, much faster)
  and no longer depends on the knox package. The Monte Carlo `p_value`
  is now `(m + 1) / (sym + 1)` (before it could be 0), and the result
  also gives the expected number of pairs (`expected`, `RR_expected`),
  the Poisson mid-p-value of Tango (2010) (`p_poisson`) and the number
  of pairs (`pairs`, `pairs_space`, `pairs_time`).
- New `kaposi_uganda`: the example of Tango (2010, Table 7.1).
  [`knox_test()`](https://fdzul.github.io/denhotspots/reference/knox_test.md)
  reproduces his Table 7.7 (unit tests and a new article in English and
  Spanish).
- [`knox()`](https://fdzul.github.io/denhotspots/reference/knox_test.md)
  is now
  [`knox_test()`](https://fdzul.github.io/denhotspots/reference/knox_test.md),
  so it does not mask
  [`knox::knox()`](https://rdrr.io/pkg/knox/man/knox.html);
  [`knox()`](https://fdzul.github.io/denhotspots/reference/knox_test.md)
  still works but is deprecated.
- Removed `sf_joint_cov()` (COVID-19 data, outside the scope of the
  package).
- New `sim_dengue`: simulated geocoded dengue cases of the metropolitan
  area of Guadalajara.
- README with the dengueverse template (English and Spanish); titles for
  all the functions.

## denhotspots 0.2.0

### Breaking changes

- R \>= 4.1.0 is now required (the package uses the native pipe `|>`).
- Only documented functions are exported. Internal helpers are no longer
  visible with `denhotspots::`.

### Bug fixes

- All packages used by the code are now declared in `DESCRIPTION`.
  Before, `Imports` was empty and functions failed when a dependency was
  not installed. Core packages are in `Imports`; packages used by a
  single function are in `Suggests` and the function asks to install
  them.
- `%>%` is now imported from magrittr, so functions that use it work
  without attaching dplyr.
- [`gihi()`](https://fdzul.github.io/denhotspots/reference/gihi.md) is
  exported again and passes the sf object straight to
  [`spdep::poly2nb()`](https://r-spatial.github.io/spdep/reference/poly2nb.html)
  (no conversion to sp needed).
- [`spatial_lgcp()`](https://fdzul.github.io/denhotspots/reference/spatial_lgcp.md)
  no longer depends on the retired packages rgeos, SDraw and raster. The
  lattice and Simpson approaches now use sf and terra and give the same
  counts and integration weights.

### Other changes

- New `Remotes`: rgeomex, deneggs and knox (GitHub). INLA is installed
  from its own repository (`Additional_repositories`).
- First unit tests (testthat).
