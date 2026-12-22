# Space-time interaction: Knox test and transmission chains

Dengue is transmitted by *Aedes aegypti*, which flies short distances,
and the virus takes days (the extrinsic and intrinsic incubation
periods) to pass from one person to the next. So, when there is local
transmission, cases are **closer in space and time** than expected if
space and time were independent. The **Knox test** (Knox 1964) counts
the pairs of cases that are close in both space (less than
`spatial_scale` metres) and time (less than `temporal_scale` days) and
compares that number with its distribution when the dates are permuted
at random (Monte Carlo). Each close pair is a **space-time link**, and
the linked cases form the **transmission chains**.

The example uses `sim_dengue`, **simulated** geocoded cases of the
metropolitan area of Guadalajara; with the real geocoded dataset the
steps are the same.

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`denhotspots`](https://github.com/fdzul/denhotspots)`)`\
[`library`](https://rdrr.io/r/base/library.html)`(`[`ggplot2`](https://ggplot2.tidyverse.org)`)`

## 1. The cases of a season

[`knox_test()`](https://fdzul.github.io/denhotspots/reference/knox_test.md)
needs a table with the coordinates (`x`, `y`) and the date of onset of
symptoms (`onset`):

\
`x`` ``<-`` `[`subset`](https://rdrr.io/r/base/subset.html)`(``sim_dengue``, ``ANO`` ``==`` ``2024``)`\
`x`` ``<-`` `[`data.frame`](https://rdrr.io/r/base/data.frame.html)`(``x ``=`` ``x``$``long``, y ``=`` ``x``$``lat``, onset ``=`` ``x``$``FEC_INI_SIGNOS_SINT``)`\
[`nrow`](https://rdrr.io/r/base/nrow.html)`(``x``)`\
`#> [1] 1680`

## 2. Knox test

The windows are 400 m (the flight range of *Ae. aegypti* plus the
movement of people around the house) and 20 days (the time between two
cases of the same chain); the coordinates are projected (`crs = 6372`,
EPSG:6372 Mexico ITRF2008 / LCC, metres, with a distance error below 1 %
in Mexico) and the test uses 1,000 permutations.

\
`res`` ``<-`` `[`knox_test`](https://fdzul.github.io/denhotspots/reference/knox_test.md)`(``x ``=`` ``x``, crs ``=`` ``6372``, temporal_scale ``=`` ``20``, spatial_scale ``=`` ``400``, n_sim ``=`` ``1000``,`\
`                 sp_link ``=`` ``FALSE``, planar_coord ``=`` ``FALSE``)`

\
`res``$``knox`\
`#> $knox`\
`#> [1] 4111`\
`#> `\
`#> $p_value`\
`#> [1] 0.000999001`\
`#> `\
`#> $RR`\
`#> [1] 1.134182`\
`#> `\
`#> $expected`\
`#> [1] 3623.684`\
`#> `\
`#> $RR_expected`\
`#> [1] 1.134481`\
`#> `\
`#> $p_poisson`\
`#> [1] 1.133159e-15`\
`#> `\
`#> $pairs`\
`#> [1] 1410360`\
`#> `\
`#> $pairs_space`\
`#> [1] 15593`\
`#> `\
`#> $pairs_time`\
`#> [1] 327756`

- `knox`: number of pairs of cases close in space and time (space-time
  links);
- `p_value`: Monte Carlo p-value, the proportion of the permutations of
  the onsets (plus the observed one) with at least as many pairs;
- `RR`: observed pairs divided by the mean of the permutations;
- `expected`: expected pairs if space and time were independent,
  `pairs_space * pairs_time / pairs` (Knox 1964);
- `RR_expected`: observed pairs divided by `expected`;
- `p_poisson`: Poisson mid-p-value, the one used by Tango (2010);
- `pairs`, `pairs_space`, `pairs_time`: all the pairs of cases, and
  those close in space and in time.

A small p-value (and `RR` \> 1) means space-time interaction: local
transmission. The article [Knox test: validation with the data of
Tango](https://fdzul.github.io/denhotspots/articles/knox_tango_en.md)
checks these numbers against a published example.

## 3. Map of the transmission chains

`res$space_time_link` has one line per link (EPSG:4326) and `res$x` the
cases (in projected coordinates). The static map shows the links and the
linked cases coloured by epidemiological week; the grey points are cases
without a link.

\
`cases`` ``<-`` ``sf``::`[`st_as_sf`](https://r-spatial.github.io/sf/reference/st_as_sf.html)`(``res``$``x``, coords ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"x"``, ``"y"``)``, crs ``=`` ``6372``)`\
`cases`` ``<-`` ``sf``::`[`st_transform`](https://r-spatial.github.io/sf/reference/st_transform.html)`(``cases``, ``4326``)`\
`cases``$``week`` ``<-`` `[`cut`](https://rdrr.io/r/base/cut.html)`(``lubridate``::`[`epiweek`](https://lubridate.tidyverse.org/reference/week.html)`(``cases``$``onset``)``, `[`c`](https://rdrr.io/r/base/c.html)`(``0``, ``25``, ``30``, ``35``, ``40``, ``45``, ``53``)``,`\
`                  labels ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"1-25"``, ``"26-30"``, ``"31-35"``, ``"36-40"``, ``"41-45"``, ``"46-53"``)``)`\
`linked`` ``<-`` `[`lengths`](https://rdrr.io/r/base/lengths.html)`(``sf``::`[`st_intersects`](https://r-spatial.github.io/sf/reference/geos_binary_pred.html)`(``cases``, ``sf``::`[`st_buffer`](https://r-spatial.github.io/sf/reference/geos_unary.html)`(``res``$``space_time_link``, ``1``)``)``)`` ``>`` ``0`\
\
`loc`` ``<-`` ``rgeomex``::`[`extract_locality`](https://fdzul.github.io/rgeomex/reference/extract_locality.html)`(``cve_edo ``=`` ``"14"``,`\
`                                 locality ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"Guadalajara"``, ``"Zapopan"``, ``"Tlaquepaque"``, ``"Tonalá"``)``)`\
`pal`` ``<-`` `[`c`](https://rdrr.io/r/base/c.html)`(``"#2166AC"``, ``"#1B9E77"``, ``"#A6D854"``, ``"#F2B134"``, ``"#E6550D"``, ``"#B2182B"``)`\
\
[`ggplot`](https://ggplot2.tidyverse.org/reference/ggplot.html)`(``)`` ``+`\
`    `[`geom_sf`](https://ggplot2.tidyverse.org/reference/ggsf.html)`(``data ``=`` ``loc``, fill ``=`` ``"grey93"``, colour ``=`` ``NA``)`` ``+`\
`    `[`geom_sf`](https://ggplot2.tidyverse.org/reference/ggsf.html)`(``data ``=`` ``cases``[``!``linked``, ``]``, colour ``=`` ``"grey55"``, size ``=`` ``0.3``)`` ``+`\
`    `[`geom_sf`](https://ggplot2.tidyverse.org/reference/ggsf.html)`(``data ``=`` ``res``$``space_time_link``, colour ``=`` ``"grey40"``, linewidth ``=`` ``0.25``, alpha ``=`` ``0.6``)`` ``+`\
`    `[`geom_sf`](https://ggplot2.tidyverse.org/reference/ggsf.html)`(``data ``=`` ``cases``[``linked``, ``]``, `[`aes`](https://ggplot2.tidyverse.org/reference/aes.html)`(``colour ``=`` ``week``)``, size ``=`` ``0.8``)`` ``+`\
`    `[`scale_colour_manual`](https://ggplot2.tidyverse.org/reference/scale_manual.html)`(``values ``=`` ``pal``, name ``=`` ``"Week"``)`` ``+`\
`    `[`theme_void`](https://ggplot2.tidyverse.org/reference/ggtheme.html)`(``)`

![Space-time links (400 m, 20 days) of the cases of
2024.](knox-chains-1.png)

Space-time links (400 m, 20 days) of the cases of 2024.

The same map, interactive: click a case to see its date of onset, and
use the layer control to show or hide each layer.

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`leaflet`](https://rstudio.github.io/leaflet/)`)`\
\
`cases`` ``<-`` ``sf``::`[`st_as_sf`](https://r-spatial.github.io/sf/reference/st_as_sf.html)`(``res``$``x``, coords ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"x"``, ``"y"``)``, crs ``=`` ``6372``)`\
`cases`` ``<-`` ``sf``::`[`st_transform`](https://r-spatial.github.io/sf/reference/st_transform.html)`(``cases``, ``4326``)`\
`cases``$``week`` ``<-`` `[`cut`](https://rdrr.io/r/base/cut.html)`(``lubridate``::`[`epiweek`](https://lubridate.tidyverse.org/reference/week.html)`(``cases``$``onset``)``, `[`c`](https://rdrr.io/r/base/c.html)`(``0``, ``25``, ``30``, ``35``, ``40``, ``45``, ``53``)``,`\
`                  labels ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"1-25"``, ``"26-30"``, ``"31-35"``, ``"36-40"``, ``"41-45"``, ``"46-53"``)``)`\
`linked`` ``<-`` `[`lengths`](https://rdrr.io/r/base/lengths.html)`(``sf``::`[`st_intersects`](https://r-spatial.github.io/sf/reference/geos_binary_pred.html)`(``cases``, ``sf``::`[`st_buffer`](https://r-spatial.github.io/sf/reference/geos_unary.html)`(``res``$``space_time_link``, ``1``)``)``)`` ``>`` ``0`\
`pal`` ``<-`` `[`colorFactor`](https://rstudio.github.io/leaflet/reference/colorNumeric.html)`(`[`c`](https://rdrr.io/r/base/c.html)`(``"#2166AC"``, ``"#1B9E77"``, ``"#A6D854"``, ``"#F2B134"``, ``"#E6550D"``, ``"#B2182B"``)``,`\
`                   ``cases``$``week``)`\
\
[`leaflet`](https://rstudio.github.io/leaflet/reference/leaflet.html)`(``width ``=`` ``"100%"``, height ``=`` ``560``)`` ``|>`\
`    `[`addProviderTiles`](https://rstudio.github.io/leaflet/reference/addProviderTiles.html)`(``"CartoDB.Positron"``)`` ``|>`\
`    `[`addCircleMarkers`](https://rstudio.github.io/leaflet/reference/map-layers.html)`(``data ``=`` ``cases``[``!``linked``, ``]``, radius ``=`` ``2``, stroke ``=`` ``FALSE``,`\
`                     fillColor ``=`` ``"grey"``, fillOpacity ``=`` ``0.6``, group ``=`` ``"Cases without link"``)`` ``|>`\
`    `[`addPolylines`](https://rstudio.github.io/leaflet/reference/map-layers.html)`(``data ``=`` ``res``$``space_time_link``, color ``=`` ``"#555555"``, weight ``=`` ``1``,`\
`                 opacity ``=`` ``0.6``, group ``=`` ``"Space-time links"``)`` ``|>`\
`    `[`addCircleMarkers`](https://rstudio.github.io/leaflet/reference/map-layers.html)`(``data ``=`` ``cases``[``linked``, ``]``, radius ``=`` ``3.5``, stroke ``=`` ``FALSE``,`\
`                     fillColor ``=`` ``~``pal``(``week``)``, fillOpacity ``=`` ``0.9``,`\
`                     popup ``=`` ``~`[`paste0`](https://rdrr.io/r/base/paste.html)`(``"Onset: "``, ``onset``, ``"<br>"``, ``"Week: "``, ``week``)``,`\
`                     group ``=`` ``"Linked cases"``)`` ``|>`\
`    `[`addLegend`](https://rstudio.github.io/leaflet/reference/addLegend.html)`(``pal ``=`` ``pal``, values ``=`` ``cases``$``week``, title ``=`` ``"Epi week"``)`` ``|>`\
`    `[`addLayersControl`](https://rstudio.github.io/leaflet/reference/addLayersControl.html)`(``overlayGroups ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"Cases without link"``, ``"Space-time links"``, ``"Linked cases"``)``,`\
`                     options ``=`` `[`layersControlOptions`](https://rstudio.github.io/leaflet/reference/addLayersControl.html)`(``collapsed ``=`` ``FALSE``)``)`

The linked cases form the chains. With the real data,
[`transmission_chains_map()`](https://fdzul.github.io/denhotspots/reference/transmission_chains_map.md)
makes this map directly from the geocoded dataset:

\
[`transmission_chains_map`](https://fdzul.github.io/denhotspots/reference/transmission_chains_map.md)`(``geocoded_dataset ``=`` ``sim_dengue``,`\
`                        cve_edo ``=`` ``"14"``, locality ``=`` ``"Guadalajara"``,`\
`                        case_status ``=`` ``"Probable"``)`

## 4. The chains by season

\
`by_year`` ``<-`` `[`lapply`](https://rdrr.io/r/base/lapply.html)`(``2019``:``2024``, ``function``(``y``)`` ``{`\
`    ``d`` ``<-`` `[`subset`](https://rdrr.io/r/base/subset.html)`(``sim_dengue``, ``ANO`` ``==`` ``y``)`\
`    ``d`` ``<-`` `[`data.frame`](https://rdrr.io/r/base/data.frame.html)`(``x ``=`` ``d``$``long``, y ``=`` ``d``$``lat``, onset ``=`` ``d``$``FEC_INI_SIGNOS_SINT``)`\
`    ``k`` ``<-`` `[`knox_test`](https://fdzul.github.io/denhotspots/reference/knox_test.md)`(``x ``=`` ``d``, crs ``=`` ``6372``, temporal_scale ``=`` ``20``, spatial_scale ``=`` ``400``, n_sim ``=`` ``999``,`\
`                   sp_link ``=`` ``FALSE``, planar_coord ``=`` ``FALSE``)``$``knox`\
`    `[`data.frame`](https://rdrr.io/r/base/data.frame.html)`(``year ``=`` ``y``, cases ``=`` `[`nrow`](https://rdrr.io/r/base/nrow.html)`(``d``)``, links ``=`` ``k``$``knox``,`\
`               expected ``=`` `[`round`](https://rdrr.io/r/base/Round.html)`(``k``$``expected``, ``1``)``, RR ``=`` `[`round`](https://rdrr.io/r/base/Round.html)`(``k``$``RR``, ``2``)``,`\
`               p_value ``=`` ``k``$``p_value``, p_poisson ``=`` `[`signif`](https://rdrr.io/r/base/Round.html)`(``k``$``p_poisson``, ``3``)``)`\
`}``)`\
[`do.call`](https://rdrr.io/r/base/do.call.html)`(``rbind``, ``by_year``)`

    #>   year cases links expected   RR p_value p_poisson
    #> 1 2019  1413  2512   2181.6 1.15   0.001  2.43e-12
    #> 2 2020   414   328    240.1 1.37   0.001  3.77e-08
    #> 3 2021   259   276    161.2 1.71   0.001  1.10e-16
    #> 4 2022   597   655    497.4 1.31   0.001  7.88e-12
    #> 5 2023  1139  1747   1396.7 1.25   0.001  9.24e-20
    #> 6 2024  1680  4111   3623.7 1.13   0.001  1.13e-15

## References

- Knox EG (1964). The detection of space-time interactions. *Journal of
  the Royal Statistical Society, Series C*, 13(1), 25-30.
- Tango T (2010). *Statistical Methods for Disease Clustering*.
  Springer.
