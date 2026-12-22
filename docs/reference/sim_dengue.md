# Simulated geocoded dengue cases of the metropolitan area of Guadalajara

\*\*Simulated\*\* geocoded dengue cases (2019-2024) of Guadalajara,
Zapopan, San Pedro Tlaquepaque and Tonalá (Jalisco), with the columns of
the geocoded dataset of SINAVE. They are not real cases: they were made
to show the functions of the package (persistent hotspots, space-time
interaction, transmission chains, intensity of cases) without publishing
surveillance data.

## Usage

``` r
sim_dengue
```

## Format

A data frame with 5,502 rows (cases) and 15 columns:

- VEC_ID:

  identifier of the case (simulated).

- ANO:

  year of onset of symptoms.

- SEM:

  epidemiological week of onset of symptoms.

- FEC_INI_SIGNOS_SINT:

  date of onset of symptoms.

- IDE_EDA_ANO:

  age in years.

- IDE_SEX:

  sex (1 man, 2 woman).

- CVE_EDO_RES, DES_EDO_RES:

  state of residence (14, Jalisco).

- CVE_MPO_RES, DES_MPO_RES:

  municipality of residence.

- ESTATUS_CASO:

  status of the case (1 probable, 2 confirmed).

- DES_DIAG_FINAL:

  final diagnosis (dengue no grave, con signos de alarma, grave).

- DENGUE_SER_TRIPLEX:

  serotype (DENV-1 to DENV-4) of some confirmed cases.

- long, lat:

  coordinates of the residence (WGS84).

## Source

Simulated with \`data-raw/sim_dengue.R\`; population of Kontur
(popmex::hdx_pop2023) and localities of INEGI 2019 (rgeomex).

## Details

The cases combine three processes: background cases placed in the 400 m
H3 hexagons of Kontur 2023 (popmex) in proportion to their population;
six persistent foci active every year; and transmission chains
(secondary cases within 300 m and 3 to 18 days of a primary case). The
onset of symptoms follows a seasonal curve with the peak in the
epidemiological weeks 36 to 42. The script that makes them is
\`data-raw/sim_dengue.R\`.

## Examples

``` r
head(sim_dengue)
#>      VEC_ID  ANO SEM FEC_INI_SIGNOS_SINT IDE_EDA_ANO IDE_SEX CVE_EDO_RES
#> 1 SIM000001 2019   1          2019-01-01          17       1          14
#> 2 SIM000002 2019   1          2019-01-03          16       1          14
#> 3 SIM000003 2019   2          2019-01-07          31       2          14
#> 4 SIM000004 2019   4          2019-01-21          19       1          14
#> 5 SIM000005 2019   4          2019-01-24          14       1          14
#> 6 SIM000006 2019   4          2019-01-24          14       1          14
#>   DES_EDO_RES CVE_MPO_RES DES_MPO_RES ESTATUS_CASO              DES_DIAG_FINAL
#> 1     JALISCO          39 GUADALAJARA            1             DENGUE NO GRAVE
#> 2     JALISCO         120     ZAPOPAN            1 DENGUE CON SIGNOS DE ALARMA
#> 3     JALISCO         120     ZAPOPAN            2             DENGUE NO GRAVE
#> 4     JALISCO         120     ZAPOPAN            2             DENGUE NO GRAVE
#> 5     JALISCO          39 GUADALAJARA            2             DENGUE NO GRAVE
#> 6     JALISCO         120     ZAPOPAN            1             DENGUE NO GRAVE
#>   DENGUE_SER_TRIPLEX      long      lat
#> 1               <NA> -103.3142 20.69412
#> 2               <NA> -103.4478 20.71234
#> 3               <NA> -103.4042 20.62231
#> 4               <NA> -103.4496 20.76094
#> 5             DENV-2 -103.3729 20.65089
#> 6               <NA> -103.4531 20.72249
table(sim_dengue$ANO)
#> 
#> 2019 2020 2021 2022 2023 2024 
#> 1413  414  259  597 1139 1680 
```
