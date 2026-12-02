
<!-- README.md is generated from README.Rmd. Please edit that file -->

# weirdunits

<!-- badges: start -->

<!-- badges: end -->

weirdunits makes it possible to measure things in unusual units, like
horse lengths or Yosemite National Parks. It looks up measurements for
items in [Wikidata](https://www.wikidata.org/) and installs them as
custom units for the [units](https://r-quantities.github.io/units/)
package.

## Installation

You can install the development version of weirdunits like so:

``` r
pak::pak("elipousson/weirdunits")
```

## Setup

weirdunits uses [tidywikidatar](https://edjnet.github.io/tidywikidatar/)
to get data from Wikidata, which limits how fast it answers requests.
Turn on the tidywikidatar cache so each value is only requested once,
even across R sessions:

``` r
library(tidywikidatar)
library(units)
library(weirdunits)

tw_enable_cache()
tw_set_cache_folder(tools::R_user_dir("weirdunits", "cache"))
tw_create_cache_folder(ask = FALSE)
tw_set_language("en")
```

Wikimedia also asks that people who make many requests say who they are.
If you plan to look up more than a few items, set a user agent with
contact details:

``` r
tw_set_user_agent("my-project/0.1 (me@example.org)")
```

If you get rate limited, weirdunits waits between requests and gives up
after a few tries rather than hanging. You can adjust this with the
options `weirdunits.wikidata_wait` (seconds between requests, default
`0.25`) and `weirdunits.wikidata_retry` (number of tries, default `3`).

## Example

Many Wikipedia pages describe units of measurement, and Wikidata records
their size. `tw_get_qualified_property()` gets the values of a property
for a Wikipedia page and converts them to `units` objects. Wikidata
property IDs for common measurements, like
`unit_property$conversion_to_SI_unit`, are included in the package.

### Horse lengths

A horse length is a unit used in horse racing, and Wikidata records its
length in meters:

``` r
horse_length <- tw_get_wikipedia_page_qid(
  "https://en.wikipedia.org/wiki/Horse_length"
) |>
  tw_get_qualified_property(unit_property$conversion_to_SI_unit)

horse_length$properties$unit_value[[1]]
#> 2.4 [m]
```

`install_weird_unit()` installs the unit under the name of the Wikipedia
page, with spaces replaced by underscores. Use `symbol_fmt = "full"` to
print the whole name instead of an abbreviation:

``` r
install_weird_unit(
  name = horse_length$data$wikipedia_title,
  def = horse_length$properties$unit_value[[1]],
  symbol_fmt = "full"
)

# How many horse lengths is one kilometer?
set_units(set_units(1, "km"), "Horse_length")
#> 416.6667 [Horse_length]
```

### National parks

The same approach works for other kinds of measurements. Yosemite
National Park has an area, so it can be used to measure other areas:

``` r
yosemite <- tw_get_wikipedia_page_qid(
  "https://en.wikipedia.org/wiki/Yosemite_National_Park"
) |>
  tw_get_qualified_property(unit_property$area)

install_weird_unit(
  name = yosemite$data$wikipedia_title,
  def = yosemite$properties$unit_value[[1]],
  symbol_fmt = "full"
)

# How many Yosemites is one million acres?
set_units(set_units(1000000, "acre"), "Yosemite_National_Park")
#> 1.336841 [Yosemite_National_Park]
```

### Notable structures

Looking up each item one at a time is slow, so weirdunits includes
`notable_structures`, a table of notable buildings, towers, bridges,
dams, and other structures with their measurements already looked up.
Each measurement is a `units` value that can be used directly:

``` r
eiffel_tower <- subset(notable_structures, name == "Eiffel Tower")

install_weird_unit(
  name = eiffel_tower$name,
  def = eiffel_tower$height,
  symbol_fmt = "full"
)

# How many Eiffel Towers tall is the Empire State Building?
empire_state <- subset(notable_structures, name == "Empire State Building")
set_units(empire_state$height, "Eiffel_Tower", mode = "standard")
#> 1.372727 [Eiffel_Tower]
```

### Finding other properties

`unit_property` is a short list of properties that take units.
`wikidata_quantity_property` describes every Wikidata property that
holds a quantity or a date, including the kind of unit it uses, so you
can look for others:

``` r
wikidata_quantity_property |>
  subset(dimension %in% "duration", c(id, name))
#> # A tibble: 38 × 2
#>    id    name                   
#>    <chr> <chr>                  
#>  1 P1390 match_time_of_event    
#>  2 P2047 duration               
#>  3 P2097 term_length_of_position
#>  4 P2114 half_life              
#>  5 P2146 orbital_period         
#>  6 P2147 rotation_period        
#>  7 P2208 average_shot_length    
#>  8 P2250 life_expectancy        
#>  9 P2257 event_interval         
#> 10 P2362 time_to_altitude       
#> # ℹ 28 more rows
```

## Improving the data

The measurements come from Wikidata, and some of them are wrong or
describe part of a structure instead of the whole (a tower of a
building, for example). Wikidata can be edited by anyone, so fixing a
value there helps everyone who uses it.
[`data-raw/wikidata_issues.csv`](data-raw/wikidata_issues.csv) lists the
values that `notable_structures` works around, with a link to each item.
If you correct a value, please cite a source, and add an “applies to
part” qualifier to measurements that are about a part of a structure.
The [Wikidata
introduction](https://www.wikidata.org/wiki/Wikidata:Introduction)
explains how to get started. Corrections show up in `notable_structures`
the next time `data-raw/buildings.R` is run.
