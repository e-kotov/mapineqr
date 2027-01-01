# Get a list of available data sources

Get a list of available data sources

## Usage

``` r
mi_sources(level, year = NULL, limit = 2500)
```

## Arguments

- level:

  a `character` string specifying the NUTS level ("0", "1", "2", or
  "3"). You can also always check valid NUTS levels using
  [`mi_nuts_levels`](http://www.ekotov.pro/mapineqr/reference/mi_nuts_levels.md).

- year:

  an `integer` of length 1, specifying the year. Optional.

- limit:

  An `integer` specifying the maximum number of results to return.
  Default is 2500. This default should be enough for most uses, as it is
  well above the number of NUTS 3 regions in the EU. The maximum limited
  by the API is 10000.

## Value

a `tibble` of sources with the following columns:

- `source_name`: name of the data source

- `short_description`: short description of the data source

- `description`: description of the data source

## Examples

``` r

# \donttest{
# get up to 10 sources for NUTS level 3
mi_sources("3", limit = 10)
#> # A tibble: 10 × 3
#>    source_name        short_description      description                        
#>    <chr>              <chr>                  <chr>                              
#>  1 eheso_budgetclass  "Acad. Budget"         Academic Budget by, year, NUTS 1, …
#>  2 eheso_expendclass  "Acad. Expenditure"    Academic Expenditure by, year, NUT…
#>  3 eheso_fundingclass "Acad. Funding"        Academic Funding by, year, NUTS 1,…
#>  4 eheso_graduates    "Acad. Graduates"      Academic Graduates by year, citize…
#>  5 DEMO_R_D3AREA      "Area of regions"      Area by NUTS 3 region (ESTAT)      
#>  6 PROJ_19RAASFR3     "Fertility assumption" Assumptions for fertility rates by…
#>  7 PROJ_19RAASMR3     "Death assumptions"    Assumptions for probability of dyi…
#>  8 BD_HGNACE2_R3      "Business demography " Business demography and high growt…
#>  9 BD_SIZE_R3         "Business demography " Business demography by size class …
#> 10 CENS_11DWOB_R3     "Dwellings by groups"  Conventional dwellings by occupanc…

# get all sources for NUTS level 3 and year 2020
mi_sources("3", year = 2020)
#> # A tibble: 24 × 3
#>    source_name        short_description      description                        
#>    <chr>              <chr>                  <chr>                              
#>  1 eheso_budgetclass  "Acad. Budget"         Academic Budget by, year, NUTS 1, …
#>  2 eheso_expendclass  "Acad. Expenditure"    Academic Expenditure by, year, NUT…
#>  3 eheso_fundingclass "Acad. Funding"        Academic Funding by, year, NUTS 1,…
#>  4 eheso_graduates    "Acad. Graduates"      Academic Graduates by year, citize…
#>  5 PROJ_19RAASFR3     "Fertility assumption" Assumptions for fertility rates by…
#>  6 PROJ_19RAASMR3     "Death assumptions"    Assumptions for probability of dyi…
#>  7 BD_HGNACE2_R3      "Business demography " Business demography and high growt…
#>  8 BD_SIZE_R3         "Business demography " Business demography by size class …
#>  9 eter               "Higher Ed Institutes" Count of higher education institut…
#> 10 DEMO_R_MAGEC3      "Deaths by goups"      Deaths by age group, sex and NUTS …
#> # ℹ 14 more rows

# }
```
