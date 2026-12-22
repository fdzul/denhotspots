# Kaposi's sarcoma in the West Nile district of Uganda

Grid coordinates of the homes and year of onset of the 22 patients with
Kaposi's sarcoma in the West Nile district of Uganda, 1958-1974. It is
the example of Tango (2010, chapter 7) for the tests of space-time
clustering, and it is used to check \[knox_test()\] against his Table
7.7.

## Usage

``` r
kaposi_uganda
```

## Format

A data frame with 22 rows and 4 columns:

- case:

  case number.

- x, y:

  eastings and northings of the home (km).

- onset:

  year of onset.

## Source

Tango T (2010). \*Statistical Methods for Disease Clustering\*.
Springer, Table 7.1 (data from McHardy et al. 1984).

## Examples

``` r
kaposi_uganda
#>    case     x     y onset
#> 1     1 266.8 334.3  1958
#> 2     2 304.4 379.3  1959
#> 3     3 265.5 315.0  1960
#> 4     4 265.0 314.0  1960
#> 5     5 264.2 323.0  1962
#> 6     6 288.7 265.2  1962
#> 7     7 290.2 294.3  1964
#> 8     8 265.6 318.2  1964
#> 9     9 263.7 344.4  1965
#> 10   10 271.3 333.5  1966
#> 11   11 267.4 344.4  1968
#> 12   12 267.4 344.4  1968
#> 13   13 276.5 344.6  1968
#> 14   14 260.2 358.2  1971
#> 15   15 264.0 296.8  1972
#> 16   16 263.8 344.3  1972
#> 17   17 300.5 373.0  1972
#> 18   18 270.8 326.1  1973
#> 19   19 258.7 344.8  1974
#> 20   20 282.7 322.3  1974
#> 21   21 265.3 314.9  1974
#> 22   22 285.3 261.0  1974
knox_test(x = kaposi_uganda, crs = NULL, spatial_scale = 2, temporal_scale = 0, n_sim = 999,
          sp_link = FALSE, planar_coord = TRUE)$knox
#> $knox
#> [1] 2
#> 
#> $p_value
#> [1] 0.032
#> 
#> $RR
#> [1] 6.55082
#> 
#> $expected
#> [1] 0.3246753
#> 
#> $RR_expected
#> [1] 6.16
#> 
#> $p_poisson
#> [1] 0.02352772
#> 
#> $pairs
#> [1] 231
#> 
#> $pairs_space
#> [1] 5
#> 
#> $pairs_time
#> [1] 15
#> 
```
