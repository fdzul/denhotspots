# Changelog

## denhotspots (development version)

- [`knox_test()`](https://fdzul.github.io/denhotspots/reference/knox_test.md)
  uses the argument names shared with
  [`transmission_chains_map()`](https://fdzul.github.io/denhotspots/reference/transmission_chains_map.md)
  and
  [`densnv::mp_active_foci()`](https://fdzul.github.io/densnv/reference/mp_active_foci.html):
  `spatial_scale` and `temporal_scale` (their abbreviations `ds` and
  `dt` are still accepted) and `n_sim` (was `sym`; `sym` still works,
  with a deprecation warning). The results do not change.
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
- [`transmission_chains_map()`](https://fdzul.github.io/denhotspots/reference/transmission_chains_map.md)
  has the arguments `spatial_scale`, `temporal_scale` and `n_sim`
  (spatial and temporal scales and permutations of the Knox test), which
  were fixed in the code (400 m, 20 days, 1000); the defaults are now
  400 m, 21 days and 999 permutations, the same as
  [`densnv::mp_active_foci()`](https://fdzul.github.io/densnv/reference/mp_active_foci.html).
- [`transmission_chains_map()`](https://fdzul.github.io/denhotspots/reference/transmission_chains_map.md)
  uses the argument names shared with
  [`densnv::mp_active_foci()`](https://fdzul.github.io/densnv/reference/mp_active_foci.html):
  `case_status` (was `dengue_cases`), `spatial_scale` and
  `temporal_scale` (their abbreviations `ds` and `dt` are also
  accepted), `n_sim` (was `sym`) and `active_transmission_days` (was
  `active_days`). The old names still work, with a deprecation warning.
- [`transmission_chains_map()`](https://fdzul.github.io/denhotspots/reference/transmission_chains_map.md)
  has the argument `map_engine` (`"mapview"`, default, `"leaflet"` or
  `"mapgl"`), with the map style of
  [`densnv::mp_active_foci()`](https://fdzul.github.io/densnv/reference/mp_active_foci.html):
  five basemaps that can be turned on and off, the layers in a
  collapsible control, one legend per layer, popups and a button to
  return to the state or locality; no basemap needs an API key. In the
  mapview map the chains are drawn with the colour of each week given
  directly (mapview’s `zcol` changed the colours when some weeks were
  absent).
- [`transmission_chains_map()`](https://fdzul.github.io/denhotspots/reference/transmission_chains_map.md):
  `case_status` (before `dengue_cases`) now filters the cases of the
  transmission chains (Knox test and links) in any combination of
  “Probable” (1), “Confirmado” (2) and “Descartado” (3), default
  probable and confirmed; before, “Probable” and “Confirmado” gave the
  same chains. The layers of the accumulated probable and confirmed
  cases are always mapped. Discarded cases (`ESTATUS_CASO` 3) are no
  longer counted as probable. Each layer has its own legend, shown or
  hidden with the layer.
- [`transmission_chains_map()`](https://fdzul.github.io/denhotspots/reference/transmission_chains_map.md):
  the layer of active transmission uses the probable and confirmed cases
  with onset in the `active_transmission_days` days (default 28: 21 days
  of incubation plus one week) up to `ref_date` (default, the last date
  of onset of the report). Before, it used the epidemiological weeks of
  the computer’s date, with no year.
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
