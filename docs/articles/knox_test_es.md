# Interacción espacio-temporal: prueba de Knox y cadenas de transmisión

El dengue lo transmite *Aedes aegypti*, que vuela distancias cortas, y
el virus tarda días (los periodos de incubación extrínseco e intrínseco)
en pasar de una persona a otra. Por eso, cuando hay transmisión local,
los casos están **más cerca en el espacio y en el tiempo** de lo
esperado si espacio y tiempo fueran independientes. La **prueba de
Knox** (Knox 1964) cuenta los pares de casos cercanos a la vez en el
espacio (a menos de `spatial_scale` metros) y en el tiempo (a menos de
`temporal_scale` días) y compara ese número con su distribución cuando
las fechas se permutan al azar (Monte Carlo). Cada par cercano es un
**vínculo espacio-temporal**, y los casos vinculados forman las
**cadenas de transmisión**.

El ejemplo usa `sim_dengue`, casos geocodificados **simulados** de la
zona metropolitana de Guadalajara; con la base geocodificada real los
pasos son los mismos.

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`denhotspots`](https://github.com/fdzul/denhotspots)`)`\
[`library`](https://rdrr.io/r/base/library.html)`(`[`ggplot2`](https://ggplot2.tidyverse.org)`)`

## 1. Los casos de una temporada

[`knox_test()`](https://fdzul.github.io/denhotspots/reference/knox_test.md)
necesita una tabla con las coordenadas (`x`, `y`) y la fecha de inicio
de síntomas (`onset`):

\
`x`` ``<-`` `[`subset`](https://rdrr.io/r/base/subset.html)`(``sim_dengue``, ``ANO`` ``==`` ``2024``)`\
`x`` ``<-`` `[`data.frame`](https://rdrr.io/r/base/data.frame.html)`(``x ``=`` ``x``$``long``, y ``=`` ``x``$``lat``, onset ``=`` ``x``$``FEC_INI_SIGNOS_SINT``)`\
[`nrow`](https://rdrr.io/r/base/nrow.html)`(``x``)`\
`#> [1] 1680`

## 2. Prueba de Knox

Las ventanas son 400 m (el rango de vuelo de *Ae. aegypti* más el
movimiento de las personas alrededor de la casa) y 20 días (el tiempo
entre dos casos de la misma cadena); las coordenadas se proyectan
(`crs = 6372`, EPSG:6372 México ITRF2008 / LCC, en metros, con un error
de distancia menor de 1 % en México) y la prueba usa 1,000
permutaciones.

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

- `knox`: número de pares de casos cercanos en espacio y tiempo
  (vínculos espacio-temporales);
- `p_value`: p de Monte Carlo, la proporción de las permutaciones de las
  fechas de inicio (más la observada) con al menos tantos pares;
- `RR`: pares observados entre la media de las permutaciones;
- `expected`: pares esperados si espacio y tiempo fueran independientes,
  `pairs_space * pairs_time / pairs` (Knox 1964);
- `RR_expected`: pares observados entre `expected`;
- `p_poisson`: p de Poisson *mid-p*, el que usa Tango (2010);
- `pairs`, `pairs_space`, `pairs_time`: todos los pares de casos, y los
  cercanos en espacio y en tiempo.

Un p pequeño (y `RR` \> 1) indica interacción espacio-temporal:
transmisión local. El artículo [Prueba de Knox: validación con los datos
de Tango](https://fdzul.github.io/denhotspots/articles/knox_tango_es.md)
compara estos números con un ejemplo publicado.

## 3. Mapa de las cadenas de transmisión

`res$space_time_link` tiene una línea por vínculo (EPSG:4326) y `res$x`
los casos (en coordenadas proyectadas). El mapa estático muestra los
vínculos y los casos vinculados coloreados por semana epidemiológica;
los puntos grises son casos sin vínculo.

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
`    `[`scale_colour_manual`](https://ggplot2.tidyverse.org/reference/scale_manual.html)`(``values ``=`` ``pal``, name ``=`` ``"Semana"``)`` ``+`\
`    `[`theme_void`](https://ggplot2.tidyverse.org/reference/ggtheme.html)`(``)`

![Vínculos espacio-temporales (400 m, 20 días) de los casos de
2024.](knox-es-chains-1.png)

Vínculos espacio-temporales (400 m, 20 días) de los casos de 2024.

El mismo mapa, interactivo: da clic en un caso para ver su fecha de
inicio de síntomas, y usa el control de capas para mostrar u ocultar
cada capa.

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
`                     fillColor ``=`` ``"grey"``, fillOpacity ``=`` ``0.6``, group ``=`` ``"Casos sin vínculo"``)`` ``|>`\
`    `[`addPolylines`](https://rstudio.github.io/leaflet/reference/map-layers.html)`(``data ``=`` ``res``$``space_time_link``, color ``=`` ``"#555555"``, weight ``=`` ``1``,`\
`                 opacity ``=`` ``0.6``, group ``=`` ``"Vínculos espacio-temporales"``)`` ``|>`\
`    `[`addCircleMarkers`](https://rstudio.github.io/leaflet/reference/map-layers.html)`(``data ``=`` ``cases``[``linked``, ``]``, radius ``=`` ``3.5``, stroke ``=`` ``FALSE``,`\
`                     fillColor ``=`` ``~``pal``(``week``)``, fillOpacity ``=`` ``0.9``,`\
`                     popup ``=`` ``~`[`paste0`](https://rdrr.io/r/base/paste.html)`(``"Inicio de síntomas: "``, ``onset``, ``"<br>"``, ``"Semana: "``, ``week``)``,`\
`                     group ``=`` ``"Casos vinculados"``)`` ``|>`\
`    `[`addLegend`](https://rstudio.github.io/leaflet/reference/addLegend.html)`(``pal ``=`` ``pal``, values ``=`` ``cases``$``week``, title ``=`` ``"Semana epi."``)`` ``|>`\
`    `[`addLayersControl`](https://rstudio.github.io/leaflet/reference/addLayersControl.html)`(``overlayGroups ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"Casos sin vínculo"``, ``"Vínculos espacio-temporales"``, ``"Casos vinculados"``)``,`\
`                     options ``=`` `[`layersControlOptions`](https://rstudio.github.io/leaflet/reference/addLayersControl.html)`(``collapsed ``=`` ``FALSE``)``)`

Los casos vinculados forman las cadenas. Con los datos reales,
[`transmission_chains_map()`](https://fdzul.github.io/denhotspots/reference/transmission_chains_map.md)
hace este mapa directamente desde la base geocodificada:

\
[`transmission_chains_map`](https://fdzul.github.io/denhotspots/reference/transmission_chains_map.md)`(``geocoded_dataset ``=`` ``sim_dengue``,`\
`                        cve_edo ``=`` ``"14"``, locality ``=`` ``"Guadalajara"``,`\
`                        case_status ``=`` ``"Probable"``)`

## 4. Las cadenas por temporada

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

En las seis temporadas simuladas hay interacción espacio-temporal (p \<
0.001); el RR es mayor en los años con pocos casos, cuando los casos que
hay están más agrupados en cadenas.

## Referencias

- Knox EG (1964). The detection of space-time interactions. *Journal of
  the Royal Statistical Society, Series C*, 13(1), 25-30.
- Tango T (2010). *Statistical Methods for Disease Clustering*.
  Springer.
