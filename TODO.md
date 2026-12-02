# TODO

## Concept: dated statements with earliest, latest, and circa qualifiers

> **Status: not decided.** This is a concept to revisit, not a commitment. Nothing
> here has been started, and it may turn out not to be worth doing.

### Background

`as_weird_date()` and the `date` column of `tw_get_qualified_property()`'s
`qualifiers` tibble convert Wikidata times to
[messydates](https://github.com/globalgov/messydates) `mdate` vectors. They keep
precision (day to century), handle years before the common era, and warn about
Julian-calendar dates.

They don't cover how uncertain a date is, because that is recorded on
**time-valued main statements**, which this package doesn't read. It only reads
quantity statements (lengths, areas, half-lives) and the qualifiers attached to
them. On a statement such as inception (P571) or date of birth (P569), Wikidata
uses these qualifiers:

| Qualifier | Property | Meaning | EDTF |
|---|---|---|---|
| earliest date | P1319 | the date is no earlier than this | start of a range |
| latest date | P1326 | the date is no later than this | end of a range |
| sourcing circumstances = circa | P1480 = Q5727902 | the date is approximate | `~` |

Neither the earliest/latest nor the circa qualifiers apply to the quantity
statements the package reads now. (Circa on a quantity means the measurement is
approximate, which is a different thing.)

### Idea

A new function, possibly `tw_get_dated_property()`, for time-valued properties
(the `datatype == "time"` rows of `wikidata_quantity_property`, such as inception
or `point_in_time`), returning one row per statement with:

- the statement's date as an `mdate` (using `wikidata_time_to_edtf()`)
- earliest and latest bounds, combined into a range when present
- circa, as an approximate date
- rank, and the same `id`, `property`, and label columns as
  `tw_get_qualified_property()` where that helps

A possible first use is an inception or opening date for `notable_structures`.

### Rough plan

1. Check real data first: how often do inception (P571), birth/death (P569/P570),
   and similar properties carry P1319, P1326, or P1480? Query counts per
   property. The Query Service times out on the largest properties (P571,
   P580), so sample or use a single property at a time.
2. Check how Wikidata represents the combinations:
   - a statement with both earliest and latest, one of them, or neither
   - circa together with a range
   - statements where earliest/latest have a different precision than the
     main value
   - the `before`/`after` fields of the time value itself (always `0` in the
     values seen so far, so they may be unused)
3. Settle the EDTF mapping, for example:
   - earliest and latest: `"1887..1889"`
   - earliest only: `"1887.."`, latest only: `"..1889"`
   - circa: `"~1887"` (messydates writes the approximate marker as a prefix)
   - earliest, latest, and circa together
4. Write the tests first, using mocked items shaped like `get_wikidata_item()`
   (see `tests/testthat/test-date-qualifiers.R`), plus a live test behind
   `WEIRDUNITS_LIVE_TESTS`.
5. Reuse what exists: `wikidata_time_to_edtf()` for the conversion and
   `get_wikidata_item()` for the cached items, so it needs no extra requests.
6. Decide the dependency: messydates stays in Suggests, with EDTF strings as
   the fallback, as for the `date` column now.

### Open questions

- Is a new exported function the right shape, or should the dated statements be
  an argument of an existing function?
- Should earliest/latest produce a range, or keep the main date and add the
  bounds as separate columns?
- Does `as_weird_date()` need `earliest`, `latest`, and `circa` arguments so
  callers who already have those values can combine them?
- Is any of this needed if `notable_structures` never gets dates?

## Known gaps in date handling

These apply to what exists now and are independent of the concept above.

- **Julian calendar:** values are returned as written with a warning, not
  converted to the Gregorian calendar. The warning is raised once per call and
  can be noisy for ancient subjects.
- **BCE decades and centuries:** returned as `NA` with a warning. How Wikidata
  numbers them hasn't been checked.
- **Millennium and coarser precision:** returned as `NA` with a warning. About
  0.1% of floruit statements and 0.02% of discovery dates are this coarse, so it
  hasn't been worth supporting (the [era](https://github.com/joeroe/era) package
  was considered for it).
- **Resolving to a `Date`:** `as.Date(x, vmin)` returned `NA` for a decade such
  as `"188X"` with messydates 1.1.1. It hasn't been tested on century ranges
  (`"1701..1800"`) or with newer messydates versions.
- **`value` and `date` use different year numbering** for the same BCE date
  (`value` follows Wikidata and has no year 0, `date` is astronomical). This is
  documented in `tw_get_qualified_property()`, but could confuse users.
