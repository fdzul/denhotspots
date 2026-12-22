# Map of the transmission chains

Applies the Knox test to the geocoded cases of a state or locality and
maps the space-time links (transmission chains) coloured by
epidemiological week, with the accumulated probable and confirmed cases
and the cases of the last four epidemiological weeks.

## Usage

``` r
transmission_chains_map(
  geocoded_dataset,
  cve_edo,
  locality,
  case_status = c("Probable", "Confirmado"),
  spatial_scale = 400,
  temporal_scale = 21,
  n_sim = 999,
  ref_date = NULL,
  active_transmission_days = 28,
  map_engine = c("mapview", "leaflet", "mapgl"),
  ...
)
```

## Arguments

- geocoded_dataset:

  is the dengue geocoded dataset.

- cve_edo:

  is the id of state.

- locality:

  is the target locality

- case_status:

  case status (column \`ESTATUS_CASO\` of SINAVE) of the cases used to
  build the transmission chains (Knox test and space-time links), as
  names or codes in any combination: "Probable" (1), "Confirmado" (2)
  and "Descartado" (3). Default \`c("Probable", "Confirmado")\`. It does
  not change the layers of the accumulated probable and confirmed cases,
  which are always mapped.

- spatial_scale:

  spatial scale of the Knox test and of the space-time links, in metres:
  two cases are linked when they are at most \`spatial_scale\` apart.
  Default 400 m (flight range of \*Aedes aegypti\*). Its abbreviation
  \`ds\` is also accepted.

- temporal_scale:

  temporal scale of the Knox test and of the space-time links, in days:
  two cases are linked when their dates of onset are at most
  \`temporal_scale\` apart. Default 21 days (intrinsic + extrinsic
  incubation periods), as in \`densnv::mp_active_foci()\`. Its
  abbreviation \`dt\` is also accepted.

- n_sim:

  number of Monte Carlo permutations of the Knox test. Default 999, as
  in \`densnv::mp_active_foci()\`.

- ref_date:

  reference date (\`Date\` or \`"YYYY-MM-DD"\`) of the layer of active
  transmission. Default \`NULL\`, the latest date of onset of symptoms
  of the cases of the state or locality (the last date of the report).

- active_transmission_days:

  length, in days, of the window of active transmission: probable and
  confirmed cases with onset in the \`active_transmission_days\` days up
  to \`ref_date\` (both included). Default 28 days: the 21 days of the
  intrinsic and extrinsic incubation periods plus one week, so that the
  window covers the whole last epidemiological week of the report.

- map_engine:

  package used to draw the map: \`"mapview"\` (default), \`"leaflet"\`
  or \`"mapgl"\` (MapLibre). The three maps have the style of
  \`densnv::mp_active_foci()\`: five basemaps that can be turned on and
  off (Esri Dark Gray, Esri Light Gray, OpenStreetMap, World Imagery,
  OpenTopoMap), the layers in a collapsible control, one legend per
  layer (shown and hidden with its layer), popups and a button to return
  to the state or locality. The mapgl map opens with the Positron style
  of OpenFreeMap and the leaflet and mapview maps with Esri Light Gray;
  none of them needs an API key.

- ...:

  abbreviations and deprecated argument names, still accepted: \`ds\`
  (\`spatial_scale\`) and \`dt\` (\`temporal_scale\`); deprecated, with
  a warning: \`dengue_cases\` (now \`case_status\`), \`sym\` (now
  \`n_sim\`) and \`active_days\` (now \`active_transmission_days\`).

## Value

the map: a mapview, leaflet or mapgl object, by \`map_engine\`.

## Author

Felipe Antonio Dzul Manzanilla <felipe.dzul.m@gmail.com>

## Examples

``` r
1+1
#> [1] 2
```
