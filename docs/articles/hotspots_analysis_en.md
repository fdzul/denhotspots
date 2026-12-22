# Persistent transmission hotspots (Getis-Ord Gi\*)

A **transmission hotspot** is a spatial unit (here, an AGEB) with many
more cases than expected, surrounded by units that also have many cases.
When the same units are hotspots year after year, they are **persistent
hotspots**: the places where dengue is transmitted every season and
where vector control gives the largest return. This article finds them
with the local statistic Getis-Ord Gi\* (Getis & Ord 1992; Ord & Getis
1995), calculated year by year.

The example uses `sim_dengue`, **simulated** geocoded cases of the
metropolitan area of Guadalajara (2019-2024); with the real geocoded
dataset the steps are the same.

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`denhotspots`](https://github.com/fdzul/denhotspots)`)`\
[`library`](https://rdrr.io/r/base/library.html)`(`[`ggplot2`](https://ggplot2.tidyverse.org)`)`

## 1. The cases

\
[`table`](https://rdrr.io/r/base/table.html)`(``sim_dengue``$``ANO``)`\
`#> `\
`#> 2019 2020 2021 2022 2023 2024 `\
`#> 1413  414  259  597 1139 1680`

## 2. The AGEB of the metropolitan area

The urban AGEB of Guadalajara, Zapopan, Tlaquepaque and Tonalá come from
[rgeomex](https://fdzul.github.io/rgeomex/):

\
`ageb`` ``<-`` ``rgeomex``::`[`extract_ageb`](https://fdzul.github.io/rgeomex/reference/extract_ageb.html)`(``locality ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"Guadalajara"``, ``"Zapopan"``, ``"Tlaquepaque"``, ``"Tonalá"``)``,`\
`                              cve_edo ``=`` ``"14"``)``$``ageb`\
`ageb`` ``<-`` ``ageb``[``, ``"CVEGEO"``]`\
[`nrow`](https://rdrr.io/r/base/nrow.html)`(``ageb``)`\
`#> [1] 1270`

## 3. Cases by AGEB and year

[`point_to_polygons()`](https://fdzul.github.io/denhotspots/reference/point_to_polygons.md)
counts the cases of each AGEB in each year; the result has one column
per year (`DENV_2019`, …, `DENV_2024`).

\
`x`` ``<-`` `[`point_to_polygons`](https://fdzul.github.io/denhotspots/reference/point_to_polygons.md)`(``x ``=`` ``sim_dengue``, y ``=`` ``ageb``, ids ``=`` ``"CVEGEO"``, time ``=`` ``ANO``,`\
`                       coords ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"long"``, ``"lat"``)``, crs ``=`` ``4326``, dis ``=`` ``"DENV"``)`\
[`head`](https://rdrr.io/r/utils/head.html)`(``sf``::`[`st_drop_geometry`](https://r-spatial.github.io/sf/reference/st_geometry.html)`(``x``)``)`\
`#>          CVEGEO DENV_2019 DENV_2020 DENV_2021 DENV_2022 DENV_2023 DENV_2024`\
`#> 1 1403900013482         1         0         0         0         1         0`\
`#> 2 1403900012696         0         0         0         0         0         0`\
`#> 3 1403900014207         0         0         0         0         2         0`\
`#> 4 1403900013020         2         0         0         0         0         0`\
`#> 5 1403900014194         0         0         1         0         1         0`\
`#> 6 1403900015243         0         0         0         0         0         1`

## 4. Hotspots with Getis-Ord Gi\*

[`gihi()`](https://fdzul.github.io/denhotspots/reference/gihi.md)
calculates Gi\* for each year with a queen-contiguity neighbourhood that
includes the AGEB itself, and marks as hotspot the AGEB whose Gi\* is
above the Bonferroni-corrected critical value (`alpha = 0.95`). It
returns, for each AGEB, the number of years it was a hotspot
(`intensity_gi`) and whether it was a hotspot at least once
(`hotspots_gi`).

\
`hotspots`` ``<-`` `[`gihi`](https://fdzul.github.io/denhotspots/reference/gihi.md)`(``x ``=`` ``x``, gi_hi ``=`` ``"gi"``, id ``=`` ``"CVEGEO"``, dis ``=`` ``"DENV"``,`\
`                 time ``=`` ``"year"``, alpha ``=`` ``0.95``)`\
[`table`](https://rdrr.io/r/base/table.html)`(``hotspots``$``intensity_gi``)`\
`#> `\
`#>    0    1    2    3    4    5    6 `\
`#> 1185   14    9   16   19   16   11`

\
[`ggplot`](https://ggplot2.tidyverse.org/reference/ggplot.html)`(``hotspots``)`` ``+`\
`    `[`geom_sf`](https://ggplot2.tidyverse.org/reference/ggsf.html)`(`[`aes`](https://ggplot2.tidyverse.org/reference/aes.html)`(``fill ``=`` `[`factor`](https://rdrr.io/r/base/factor.html)`(``intensity_gi``)``)``, colour ``=`` ``"white"``, linewidth ``=`` ``0.05``)`` ``+`\
`    `[`scale_fill_manual`](https://ggplot2.tidyverse.org/reference/scale_manual.html)`(``values ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"0"`` ``=`` ``"grey90"``, ``"1"`` ``=`` ``"#FDDBC7"``, ``"2"`` ``=`` ``"#F4A582"``,`\
`                                 ``"3"`` ``=`` ``"#D6604D"``, ``"4"`` ``=`` ``"#B2182B"``, ``"5"`` ``=`` ``"#8C0D25"``,`\
`                                 ``"6"`` ``=`` ``"#67001F"``)``,`\
`                      name ``=`` ``"Years as\nhotspot"``)`` ``+`\
`    `[`theme_void`](https://ggplot2.tidyverse.org/reference/ggtheme.html)`(``)`

![Number of years (2019-2024) that each AGEB was a
hotspot.](hotspots-map-intensity-1.png)

Number of years (2019-2024) that each AGEB was a hotspot.

The AGEB that were hotspots in most years are the persistent hotspots.

## 5. How many cases are in the hotspots?

A few AGEB concentrate a large share of the cases. Sorting the AGEB from
more to fewer cases and accumulating, the curve shows the percentage of
the cases (y) in a percentage of the AGEB (x); the dashed lines are
theoretical power laws (`power_laws`).

\
`cases`` ``<-`` `[`rowSums`](https://rdrr.io/r/base/colSums.html)`(``sf``::`[`st_drop_geometry`](https://r-spatial.github.io/sf/reference/st_geometry.html)`(``x``)``[``, `[`grep`](https://rdrr.io/r/base/grep.html)`(``"^DENV_"``, `[`names`](https://rdrr.io/r/base/names.html)`(``x``)``)``]``, na.rm ``=`` ``TRUE``)`\
`d`` ``<-`` `[`data.frame`](https://rdrr.io/r/base/data.frame.html)`(``n ``=`` ``cases``, hotspots_gi ``=`` ``hotspots``$``hotspots_gi``, loc ``=`` ``"Guadalajara"``)`\
`d`` ``<-`` ``d``[`[`order`](https://rdrr.io/r/base/order.html)`(``-``d``$``n``)``, ``]`\
`d``$``id_perc_cum`` ``<-`` `[`seq_len`](https://rdrr.io/r/base/seq.html)`(`[`nrow`](https://rdrr.io/r/base/nrow.html)`(``d``)``)`` ``/`` `[`nrow`](https://rdrr.io/r/base/nrow.html)`(``d``)`` ``*`` ``100`\
`d``$``perc_cumsum_n`` ``<-`` `[`cumsum`](https://rdrr.io/r/base/cumsum.html)`(``d``$``n``)`` ``/`` `[`sum`](https://rdrr.io/r/base/sum.html)`(``d``$``n``)`` ``*`` ``100`\
\
`# share of the cases in the hotspots, and share of the AGEB they are`\
[`round`](https://rdrr.io/r/base/Round.html)`(``100`` ``*`` `[`c`](https://rdrr.io/r/base/c.html)`(``cases ``=`` `[`sum`](https://rdrr.io/r/base/sum.html)`(``d``$``n``[``d``$``hotspots_gi`` ``==`` ``1``]``)`` ``/`` `[`sum`](https://rdrr.io/r/base/sum.html)`(``d``$``n``)``,`\
`              ageb ``=`` `[`mean`](https://rdrr.io/r/base/mean.html)`(``d``$``hotspots_gi`` ``==`` ``1``)``)``, ``1``)`\
`#> cases  ageb `\
`#>  52.0   6.7`

\
[`power_law_plot`](https://fdzul.github.io/denhotspots/reference/power_law_plot.md)`(``d``)`

![Cumulative percentage of cases by percentage of
AGEB.](hotspots-power-law-1.png)

Cumulative percentage of cases by percentage of AGEB.

## References

- Getis A, Ord JK (1992). The analysis of spatial association by use of
  distance statistics. *Geographical Analysis*, 24(3), 189-206.
- Ord JK, Getis A (1995). Local spatial autocorrelation statistics:
  distributional issues and an application. *Geographical Analysis*,
  27(4), 286-306.
