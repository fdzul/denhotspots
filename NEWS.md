# denhotspots (development version)

* `spatial_lgcp()`: the approach "inlabru" works again with several localities
  (metropolitan areas); it stopped with "Sampler #1 with names (x) has no
  matching domains (geometry)". A locality without geocoded cases now stops the
  function with a clear message.
* `transmission_chains_map()`: the links no longer go through a spatial join,
  which multiplied the lines when many cases are geocoded at the same point
  (the function did not finish or the map was too large). Each link has the
  week of its most recent case and repeated lines are drawn once.
* `knox_test()`: `st_link` also gives the rows of the two cases of each link
  (`case_o`, `case_d`).
* `spatial_lgcp()`: `resolution` is now the side of the cell in metres (for
  example 500 for cells of 500 x 500 m), built in EPSG:6372; before it was in
  decimal degrees. Values below 1 stop the function with a message. In the
  approach "lattice" the cell area is in km2 and the intensity is the number
  of cases expected per cell.
* `spatial_lgcp()`: the mesh is built in metres (EPSG:6372) with
  `fmesher::fm_mesh_2d_inla()`; `deneggs::mesh()`, which fixed the sides in
  degrees, is no longer used. `k` keeps the control of `deneggs::mesh()` with
  one number, now in metres (`max.edge = c(0.3, 2) * 111320 / k`,
  `cutoff = 0.1 * 111320 / k`). The size of the mesh is printed and returned
  in `mesh_info`, with the median and largest side of the triangles inside and
  outside the locality.
* `spatial_lgcp()`: new arguments `boundary_smooth` (default 100 m) and
  `outer_m` (default 3000 m). The outline of the locality is smoothed before
  the mesh is built and an explicit outer boundary is added; INEGI outlines
  have vertices a few metres apart, and with a `cutoff` (`0.1 * 111320 / k`) above that spacing the
  interior of the locality was not refined (in Aguascalientes the mesh jumped
  from triangles of ~1,400 m to 135 m between `max_edge[1]` = 136 and 135).
* `spatial_lgcp()`: in the approaches "inlabru" and "simpson" the intensity is
  now given as cases expected per cell of `resolution` x `resolution` m, as in
  "lattice" (before it was the intensity per squared degree). The three
  approaches share one grid, a terra raster of `resolution` m over the locality
  (EPSG:6372): "lattice" counts the cases in its cells and "inlabru" and
  "simpson" predict on the centroids of the same cells, so the cells of the
  three maps coincide; each approach returns the prediction as that raster
  (`pred_raster`). `cell_size` is no longer used (before "simpson" predicted on
  points of `sf::st_sample()`, with a spacing set by the area and a random
  offset that changed in each run); the maps of "inlabru" and "simpson"
  are drawn in metres with the outline of the locality. In "simpson" the upper
  limit `pred_ul` is now the 0.975 quantile (it repeated the 0.025 quantile).
* `spatial_lgcp()`: the outputs of the three approaches (`pred`, `lambda_sf`,
  `pred_df` and `pred_sf`) have the column `year`, taken from the date of onset
  of symptoms; the new argument `onset` (default `"onset"`) names that column,
  as `longitude` and `latitude` name the coordinates (before only "simpson"
  had `year`, from a column `onset` fixed in the code, and it failed with no
  clear message when that column was missing). If the cases span more than one year, `year` is `NA` with a warning.
* `spatial_lgcp()`: the approach "inlabru" uses `sf` input (inlabru >= 2.12
  no longer accepts `sp`), predicts on `fmesher::fm_pixels()` (inlabru's
  `pixels()` was removed) and returns a ggplot map (no plotly). The element
  `loc_sp` of the output is now `loc`, the `sf` locality.
* `knox_test()` uses the argument names shared with `transmission_chains_map()`
  and `densnv::mp_active_foci()`: `spatial_scale` and `temporal_scale` (their
  abbreviations `ds` and `dt` are still accepted) and `n_sim` (was `sym`;
  `sym` still works, with a deprecation warning). The results do not change.
* `knox_test()` measures the distances in EPSG:6372 (Mexico ITRF2008 / LCC) by
  default (`crs = 6372`), with an error below 1 % in Mexico; the articles,
  `transmission_chains_map()` and `space_time_link_map()` use it instead of
  `"+proj=eqc"`, which lengthens the distances up to 7 % at the latitude of
  Guadalajara. `knox_test()` also returns the `crs` it used.
* `transmission_chains_map()` has the arguments `spatial_scale`,
  `temporal_scale` and `n_sim` (spatial and temporal scales and permutations
  of the Knox test), which were fixed in the code (400 m, 20 days, 1000); the
  defaults are now 400 m, 21 days and 999 permutations, the same as
  `densnv::mp_active_foci()`.
* `transmission_chains_map()` uses the argument names shared with
  `densnv::mp_active_foci()`: `case_status` (was `dengue_cases`),
  `spatial_scale` and `temporal_scale` (their abbreviations `ds` and `dt`
  are also accepted), `n_sim` (was `sym`) and `active_transmission_days`
  (was `active_days`). The old names still work, with a deprecation warning.
* `transmission_chains_map()` has the argument `map_engine` (`"mapview"`, default,
  `"leaflet"` or `"mapgl"`), with the map style of `densnv::mp_active_foci()`:
  five basemaps that can be turned on and off, the layers in a collapsible
  control, one legend per layer, popups and a button to return to the state or
  locality; no basemap needs an API key. In the mapview map the chains are
  drawn with the colour of each week given directly (mapview's `zcol` changed
  the colours when some weeks were absent).
* `transmission_chains_map()`: `case_status` (before `dengue_cases`) now filters the cases of the
  transmission chains (Knox test and links) in any combination of "Probable"
  (1), "Confirmado" (2) and "Descartado" (3), default probable and confirmed;
  before, "Probable" and "Confirmado" gave the same chains. The layers of the
  accumulated probable and confirmed cases are always mapped. Discarded cases
  (`ESTATUS_CASO` 3) are no longer counted as probable. Each layer has its own
  legend, shown or hidden with the layer.
* `transmission_chains_map()`: the layer of active transmission uses the
  probable and confirmed cases with onset in the `active_transmission_days` days (default
  28: 21 days of incubation plus one week) up to `ref_date` (default, the last
  date of onset of the report). Before, it used the epidemiological weeks of
  the computer's date, with no year.
* `knox_test()` now computes the Knox test itself (with a spatial index, much
  faster) and no longer depends on the knox package. The Monte Carlo
  `p_value` is now `(m + 1) / (sym + 1)` (before it could be 0), and the
  result also gives the expected number of pairs (`expected`, `RR_expected`),
  the Poisson mid-p-value of Tango (2010) (`p_poisson`) and the number of
  pairs (`pairs`, `pairs_space`, `pairs_time`).
* New `kaposi_uganda`: the example of Tango (2010, Table 7.1). `knox_test()`
  reproduces his Table 7.7 (unit tests and a new article in English and
  Spanish).
* `knox()` is now `knox_test()`, so it does not mask `knox::knox()`; `knox()` still works but is deprecated.
* Removed `sf_joint_cov()` (COVID-19 data, outside the scope of the package).
* New `sim_dengue`: simulated geocoded dengue cases of the metropolitan area of Guadalajara.
* README with the dengueverse template (English and Spanish); titles for all the functions.

# denhotspots 0.2.0

## Breaking changes

* R >= 4.1.0 is now required (the package uses the native pipe `|>`).
* Only documented functions are exported. Internal helpers are no longer
  visible with `denhotspots::`.

## Bug fixes

* All packages used by the code are now declared in `DESCRIPTION`. Before,
  `Imports` was empty and functions failed when a dependency was not
  installed. Core packages are in `Imports`; packages used by a single
  function are in `Suggests` and the function asks to install them.
* `%>%` is now imported from magrittr, so functions that use it work without
  attaching dplyr.
* `gihi()` is exported again and passes the sf object straight to
  `spdep::poly2nb()` (no conversion to sp needed).
* `spatial_lgcp()` no longer depends on the retired packages rgeos, SDraw and
  raster. The lattice and Simpson approaches now use sf and terra and give the
  same counts and integration weights.

## Other changes

* New `Remotes`: rgeomex, deneggs and knox (GitHub). INLA is installed from
  its own repository (`Additional_repositories`).
* First unit tests (testthat).
