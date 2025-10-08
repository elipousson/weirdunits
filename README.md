
<!-- README.md is generated from README.Rmd. Please edit that file -->

# weirdunits

<!-- badges: start -->

<!-- badges: end -->

The goal of weirdunits is to …

## Installation

You can install the development version of weirdunits like so:

``` r
pak::pak("elipousson/weirdunits")
```

## Example

This is a basic example which shows you how to solve a common problem:

``` r
library(tidywikidatar)
library(units)
#> udunits database from /Users/elipousson/Library/R/arm64/4.5/library/units/share/udunits/udunits2.xml
library(weirdunits)
```

One kilometer is equivalent to

``` r
one_km <- set_units(1, "km")

horse_length <- tw_get_wikipedia_page_qid(
  "https://en.wikipedia.org/wiki/Horse_length"
) |>
  suppressWarnings() |>
  tw_get_qualified_property(
    unit_property$conversion_to_SI_unit
  )

# Install horse lengths as a unit
install_weird_unit(
  name = horse_length$data$wikipedia_title,
  def = horse_length$properties$unit_value[[1]]
)

# Convert 1 km to horse lengths
set_units(one_km, "Horse_length")
#> 416.6667 [Hrs_lngth]
```

``` r
one_mi_acres <- set_units(1000000, "acre")

yosemite <- tw_get_wikipedia_page_qid(
  "https://en.wikipedia.org/wiki/Yosemite_National_Park"
) |>
  suppressWarnings() |>
  tw_get_qualified_property(
    unit_property$area
  )

install_weird_unit(
  name = yosemite$data$wikipedia_title,
  def = yosemite$properties$unit_value[[1]]
)

set_units(one_mi_acres, "Yosemite_National_Park")
#> 1.336841 [Ysmt_Ntnl_Prk]
```
