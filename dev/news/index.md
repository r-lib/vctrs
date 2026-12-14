# Changelog

## vctrs (development version)

## vctrs 0.7.4

CRAN release: 2026-12-10

- Removed the vctrs methods for sf, as these now live in sf
  ([\#2143](https://github.com/r-lib/vctrs/issues/2143)).

- Fixed a performance regression for
  [`vec_c()`](https://vctrs.r-lib.org/dev/reference/vec_c.md) and
  [`list_unchop()`](https://vctrs.r-lib.org/dev/reference/list_unchop.md)
  with many inputs
  ([\#2182](https://github.com/r-lib/vctrs/issues/2182),
  [@kevinushey](https://github.com/kevinushey)).

- Fixed a factor related
  [`structure()`](https://rdrr.io/r/base/structure.html) call for R
  4.7.0 compatibility
  ([\#2198](https://github.com/r-lib/vctrs/issues/2198)).

- Fixed `str.vctrs_vctr()` to work with the new spacing rules of
  [`utils::str()`](https://rdrr.io/r/utils/str.html) in R \>=4.7.0.

- Fixed a small protection bug
  ([\#2173](https://github.com/r-lib/vctrs/issues/2173)).

## vctrs 0.7.3

CRAN release: 2026-04-11

- Experimentally turned `KeepSource: true` on in `DESCRIPTION`.

- Fixed an accidental usage of non-API `PRVALUE()`
  ([\#2165](https://github.com/r-lib/vctrs/issues/2165)).

## vctrs 0.7.2

CRAN release: 2026-03-21

- [`vec_restore()`](https://vctrs.r-lib.org/dev/reference/vec_proxy.md)’s
  default method now consistently clears unrecognized attributes from
  `x`.

  Previously:

  ``` r

  x <- structure(1, foo = "bar")
  to <- 2
  vec_restore(x, to)
  #> structure(1, foo = "bar")

  x <- structure(1, foo = "bar")
  to <- structure(2, a = "b")
  vec_restore(x, to)
  #> structure(1, a = "b")
  ```

  Now both
  [`vec_restore()`](https://vctrs.r-lib.org/dev/reference/vec_proxy.md)
  calls consistently clear the unrecognized `foo` attribute
  ([\#2157](https://github.com/r-lib/vctrs/issues/2157)).

- [`vec_equal()`](https://vctrs.r-lib.org/dev/reference/vec_equal.md)
  now considers two objects with the same attribute names and values
  equivalent even if the attribute ordering is different. This reflects
  the fact that attributes are generally viewed as a map rather than an
  ordered list ([\#2156](https://github.com/r-lib/vctrs/issues/2156)).

- Pairlist tags and attribute names are now incorporated during object
  hashing. In practice this can come up when list elements are hashed
  inside functions like
  [`vec_unique()`](https://vctrs.r-lib.org/dev/reference/vec_unique.md)
  ([\#2154](https://github.com/r-lib/vctrs/issues/2154)).

  ``` r

  # Only difference is the attribute name
  x <- list(
    structure(1, foo = 2),
    structure(1, bar = 2)
  )
  # Used to return `x[1]`, now returns `x`
  vec_unique(x)
  ```

- vctrs is now fully compliant with the R C API.

## vctrs 0.7.1

CRAN release: 2026-01-23

- Fixed some protection issues discovered by rchk.

## vctrs 0.7.0

CRAN release: 2026-01-16

### Features

- New
  [`vec_if_else()`](https://vctrs.r-lib.org/dev/reference/vec_if_else.md)
  for performing a vectorized if-else. It is exactly the same as
  [`dplyr::if_else()`](https://dplyr.tidyverse.org/reference/if_else.html),
  but much faster and more memory efficient
  ([\#2030](https://github.com/r-lib/vctrs/issues/2030)).

- New
  [`vec_case_when()`](https://vctrs.r-lib.org/dev/reference/vec-case-and-replace.md)
  and
  [`vec_replace_when()`](https://vctrs.r-lib.org/dev/reference/vec-case-and-replace.md)
  for recoding and replacing using logical conditions
  ([\#2024](https://github.com/r-lib/vctrs/issues/2024)).

- New
  [`vec_recode_values()`](https://vctrs.r-lib.org/dev/reference/vec-recode-and-replace.md)
  and
  [`vec_replace_values()`](https://vctrs.r-lib.org/dev/reference/vec-recode-and-replace.md)
  for recoding and replacing values. In particular, this makes it easy
  to recode a vector using a lookup table
  ([\#2027](https://github.com/r-lib/vctrs/issues/2027)).

- New
  [`list_combine()`](https://vctrs.r-lib.org/dev/reference/list_combine.md)
  for combining a list of vectors together according to a set of
  `indices`. We now recommend using:

  - `list_combine(x, indices = indices, size = size)` over
    `list_unchop(x, indices = indices)`
  - `vec_c(!!!x)` over `list_unchop(x)`

  [`list_unchop()`](https://vctrs.r-lib.org/dev/reference/list_unchop.md)
  is not being deprecated, we just no longer feel like it has the best
  name or the most correct API, and all future work will be put into
  improving
  [`list_combine()`](https://vctrs.r-lib.org/dev/reference/list_combine.md).
  [`list_combine()`](https://vctrs.r-lib.org/dev/reference/list_combine.md)
  is already much more powerful than
  [`list_unchop()`](https://vctrs.r-lib.org/dev/reference/list_unchop.md),
  with new `unmatched`, `multiple`, and `slice_x` (like `slice_value` of
  [`vec_assign()`](https://vctrs.r-lib.org/dev/reference/vec_slice.md))
  arguments and the ability to provide logical `indices`.

  [`list_combine()`](https://vctrs.r-lib.org/dev/reference/list_combine.md)
  is the engine that powers
  [`vec_case_when()`](https://vctrs.r-lib.org/dev/reference/vec-case-and-replace.md),
  [`vec_replace_when()`](https://vctrs.r-lib.org/dev/reference/vec-case-and-replace.md),
  [`vec_recode_values()`](https://vctrs.r-lib.org/dev/reference/vec-recode-and-replace.md),
  [`vec_replace_values()`](https://vctrs.r-lib.org/dev/reference/vec-recode-and-replace.md),
  and parts of
  [`vec_if_else()`](https://vctrs.r-lib.org/dev/reference/vec_if_else.md).

- New
  [`vec_pany()`](https://vctrs.r-lib.org/dev/reference/parallel-operators.md)
  and
  [`vec_pall()`](https://vctrs.r-lib.org/dev/reference/parallel-operators.md),
  parallel variants of [`any()`](https://rdrr.io/r/base/any.html) and
  [`all()`](https://rdrr.io/r/base/all.html) (in the same way that
  [`pmin()`](https://rdrr.io/r/base/Extremes.html) and
  [`pmax()`](https://rdrr.io/r/base/Extremes.html) are parallel variants
  of [`min()`](https://rdrr.io/r/base/Extremes.html) and
  [`max()`](https://rdrr.io/r/base/Extremes.html)).

- New
  [`list_of_transpose()`](https://vctrs.r-lib.org/dev/reference/list_of_transpose.md)
  for transposing a `<list_of>`
  ([\#2059](https://github.com/r-lib/vctrs/issues/2059)).

- New
  [`list_of_ptype()`](https://vctrs.r-lib.org/dev/reference/list-of-attributes.md)
  and
  [`list_of_size()`](https://vctrs.r-lib.org/dev/reference/list-of-attributes.md)
  accessors.

- New
  [`vec_check_recyclable()`](https://vctrs.r-lib.org/dev/reference/vector-checks.md),
  [`list_all_recyclable()`](https://vctrs.r-lib.org/dev/reference/obj_is_list.md),
  and
  [`list_check_all_recyclable()`](https://vctrs.r-lib.org/dev/reference/obj_is_list.md).

- New `slice_value` argument for
  [`vec_assign()`](https://vctrs.r-lib.org/dev/reference/vec_slice.md)
  to optionally slice `value` by `i` before performing the assignment.
  It is an optimized form of `vec_slice(x, i) <- vec_slice(value, i)`
  that avoids materializing `vec_slice(value, i)`
  ([\#2009](https://github.com/r-lib/vctrs/issues/2009)).

- New `.size` argument for
  [`list_of()`](https://vctrs.r-lib.org/dev/reference/list_of.md) that
  can restrict the element size in addition to the element type. For
  example:

  ``` r

  # Restricts the element type, but not the size (default behavior)
  list_of(1:2, 3:4, .ptype = integer(), .size = zap())

  # Restricts the element size, but not the type
  list_of(1:2, 3:4, .ptype = zap(), .size = 2)

  # Restricts the element type and size
  list_of(1:2, 3:4, .ptype = integer(), .size = 2)
  ```

- New `.name_spec = "inner"` option for
  [`vec_c()`](https://vctrs.r-lib.org/dev/reference/vec_c.md),
  [`list_unchop()`](https://vctrs.r-lib.org/dev/reference/list_unchop.md),
  and
  [`vec_rbind()`](https://vctrs.r-lib.org/dev/reference/vec_bind.md).
  This efficiently ignores all outer names, while retaining any inner
  names ([\#1988](https://github.com/r-lib/vctrs/issues/1988)).

- New `allow_null` argument for
  [`list_all_vectors()`](https://vctrs.r-lib.org/dev/reference/obj_is_list.md),
  [`list_all_size()`](https://vctrs.r-lib.org/dev/reference/obj_is_list.md),
  [`list_check_all_vectors()`](https://vctrs.r-lib.org/dev/reference/obj_is_list.md),
  and
  [`list_check_all_size()`](https://vctrs.r-lib.org/dev/reference/obj_is_list.md),
  which skips over `NULL` when performing their respective check
  ([\#1762](https://github.com/r-lib/vctrs/issues/1762)).

- New `.size` and `.error_call` arguments for
  [`vec_interleave()`](https://vctrs.r-lib.org/dev/reference/vec_interleave.md).

- New `.finalise` argument for
  [`vec_ptype_common()`](https://vctrs.r-lib.org/dev/reference/vec_ptype.md)
  that defaults to `TRUE`. Setting this to `FALSE` lets you opt out of
  prototype finalisation, which allows
  [`vec_ptype_common()`](https://vctrs.r-lib.org/dev/reference/vec_ptype.md)
  to act like
  [`vec_ptype()`](https://vctrs.r-lib.org/dev/reference/vec_ptype.md)
  and
  [`vec_ptype2()`](https://vctrs.r-lib.org/dev/reference/vec_ptype2.md),
  which don’t finalise. This can be useful in some advanced common type
  determination cases
  ([\#2100](https://github.com/r-lib/vctrs/issues/2100)).

- The following functions are no longer experimental:

  - [`vec_fill_missing()`](https://vctrs.r-lib.org/dev/reference/vec_fill_missing.md)
  - [`vec_group_id()`](https://vctrs.r-lib.org/dev/reference/vec_group.md)
  - [`vec_group_loc()`](https://vctrs.r-lib.org/dev/reference/vec_group.md)
  - [`vec_group_rle()`](https://vctrs.r-lib.org/dev/reference/vec_group.md)
  - [`vec_locate_matches()`](https://vctrs.r-lib.org/dev/reference/vec_locate_matches.md)

### Bug fixes

- data.table’s `IDate` class now has
  [`vec_proxy()`](https://vctrs.r-lib.org/dev/reference/vec_proxy.md)
  and
  [`vec_restore()`](https://vctrs.r-lib.org/dev/reference/vec_proxy.md)
  methods, fixing a number of issues with that class
  ([\#1549](https://github.com/r-lib/vctrs/issues/1549),
  [\#1961](https://github.com/r-lib/vctrs/issues/1961),
  [\#1972](https://github.com/r-lib/vctrs/issues/1972),
  [\#1781](https://github.com/r-lib/vctrs/issues/1781)).

- `vec_detect_complete(NULL)` now returns
  [`logical()`](https://rdrr.io/r/base/logical.html), consistent with
  `vec_detect_missing(NULL)`
  ([\#1916](https://github.com/r-lib/vctrs/issues/1916)).

- [`vec_assign()`](https://vctrs.r-lib.org/dev/reference/vec_slice.md)
  no longer modifies `POSIXlt` and `vctrs_rcrd` types in place
  ([\#1951](https://github.com/r-lib/vctrs/issues/1951)).

- [`vec_interleave()`](https://vctrs.r-lib.org/dev/reference/vec_interleave.md)
  now reports the correct index in errors when `NULL`s are present.

- [`list_unchop()`](https://vctrs.r-lib.org/dev/reference/list_unchop.md)
  now assigns names correctly when overlapping `indices` are involved
  ([\#2019](https://github.com/r-lib/vctrs/issues/2019)).

- [`list_unchop()`](https://vctrs.r-lib.org/dev/reference/list_unchop.md)
  now works in an edge case with a single `NA` recycled to size 0
  ([\#1989](https://github.com/r-lib/vctrs/issues/1989)).

- [`list_unchop()`](https://vctrs.r-lib.org/dev/reference/list_unchop.md)
  now correctly respects `indices` when combining fallback data frame
  columns ([\#1975](https://github.com/r-lib/vctrs/issues/1975)).

- [`vec_locate_sorted_groups()`](https://vctrs.r-lib.org/dev/reference/vec_locate_sorted_groups.md)
  and
  [`vec_order_radix()`](https://vctrs.r-lib.org/dev/reference/order-radix.md)
  no longer crash on columns of type complex (tidyverse/dplyr#7708).

- Hashing is now supported for lists containing complex or raw vectors,
  enabling functions like
  [`vec_unique_loc()`](https://vctrs.r-lib.org/dev/reference/vec_unique.md)
  to work on these objects
  ([\#1992](https://github.com/r-lib/vctrs/issues/1992),
  [\#2046](https://github.com/r-lib/vctrs/issues/2046)).

- [`obj_check_vector()`](https://vctrs.r-lib.org/dev/reference/vector-checks.md)
  now throws a clearer error message. In particular, special info
  bullets have been added that link out to FAQ pages and explain common
  issues around incompatible S3 lists and data frames
  ([\#2061](https://github.com/r-lib/vctrs/issues/2061)).

- [`vec_rank()`](https://vctrs.r-lib.org/dev/reference/vec_rank.md) now
  throws an improved error on non-vector types, like `NULL`
  ([\#1967](https://github.com/r-lib/vctrs/issues/1967)).

- [`vec_ptype_common()`](https://vctrs.r-lib.org/dev/reference/vec_ptype.md)
  now reports more accurate error argument names
  ([\#2048](https://github.com/r-lib/vctrs/issues/2048)).

- Fixed the C level signature for the `exp_short_init_compact_seq()`
  callable.

- Methods for the deprecated testthat function `is_informative_error()`
  have been removed
  ([\#2089](https://github.com/r-lib/vctrs/issues/2089)).

### Performance

- [`vec_c()`](https://vctrs.r-lib.org/dev/reference/vec_c.md),
  [`list_unchop()`](https://vctrs.r-lib.org/dev/reference/list_unchop.md),
  [`vec_size_common()`](https://vctrs.r-lib.org/dev/reference/vec_size.md),
  [`vec_recycle_common()`](https://vctrs.r-lib.org/dev/reference/vec_recycle.md),
  [`vec_ptype_common()`](https://vctrs.r-lib.org/dev/reference/vec_ptype.md),
  [`list_sizes()`](https://vctrs.r-lib.org/dev/reference/vec_size.md),
  [`list_check_all_vectors()`](https://vctrs.r-lib.org/dev/reference/obj_is_list.md),
  and other vctrs functions that take a list of objects are now more
  performant, particularly when many small objects are provided
  ([\#2034](https://github.com/r-lib/vctrs/issues/2034),
  [\#2035](https://github.com/r-lib/vctrs/issues/2035),
  [\#2041](https://github.com/r-lib/vctrs/issues/2041),
  [\#2042](https://github.com/r-lib/vctrs/issues/2042),
  [\#2043](https://github.com/r-lib/vctrs/issues/2043),
  [\#2044](https://github.com/r-lib/vctrs/issues/2044),
  [\#2070](https://github.com/r-lib/vctrs/issues/2070)).

- [`vec_match()`](https://vctrs.r-lib.org/dev/reference/vec_match.md),
  [`vec_in()`](https://vctrs.r-lib.org/dev/reference/vec_match.md),
  [`vec_group_loc()`](https://vctrs.r-lib.org/dev/reference/vec_group.md),
  [`vec_count()`](https://vctrs.r-lib.org/dev/reference/vec_count.md),
  [`vec_unique()`](https://vctrs.r-lib.org/dev/reference/vec_unique.md)
  and other functions backed by a dictionary based implementation are
  often significantly faster, depending on the exact inputs used
  ([\#1976](https://github.com/r-lib/vctrs/issues/1976)).

- [`vec_equal()`](https://vctrs.r-lib.org/dev/reference/vec_equal.md)
  now efficiently internally recycles `x` and `y` elements of size 1
  ([\#2028](https://github.com/r-lib/vctrs/issues/2028)).

- [`list_unchop()`](https://vctrs.r-lib.org/dev/reference/list_unchop.md)
  now efficiently internally recycles `x` elements of size 1
  ([\#2013](https://github.com/r-lib/vctrs/issues/2013)).

- [`vec_assign()`](https://vctrs.r-lib.org/dev/reference/vec_slice.md)
  and `vec_slice<-()` now efficiently internally recycle `value` of size
  1.

- [`vec_assign()`](https://vctrs.r-lib.org/dev/reference/vec_slice.md)
  and `vec_slice<-()` are now more efficient with logical `i`
  ([\#2009](https://github.com/r-lib/vctrs/issues/2009)).

- [`vec_cast()`](https://vctrs.r-lib.org/dev/reference/vec_cast.md) with
  arrays no longer clones when no casting is required
  ([\#2006](https://github.com/r-lib/vctrs/issues/2006)).

### Breaking changes

- R \>=4.0.0 is now required. This is still more permissive than the
  general tidyverse policy of supporting the [5 most recent versions of
  R](https://tidyverse.org/blog/2019/04/r-version-support/).

- [`obj_is_list()`](https://vctrs.r-lib.org/dev/reference/obj_is_list.md)
  now returns `FALSE` for list arrays. Functions such as
  [`list_drop_empty()`](https://vctrs.r-lib.org/dev/reference/list_drop_empty.md)
  and
  [`list_combine()`](https://vctrs.r-lib.org/dev/reference/list_combine.md)
  validate their input using
  [`obj_is_list()`](https://vctrs.r-lib.org/dev/reference/obj_is_list.md),
  but aren’t well defined on list arrays.

- Assigning `NULL` into a `<list_of>` via `x[[i]] <- NULL` now shortens
  the list to better align with base R and the existing `$<-` and `[<-`
  methods ([\#2112](https://github.com/r-lib/vctrs/issues/2112)).

- [`as_list_of()`](https://vctrs.r-lib.org/dev/reference/list_of.md) on
  an existing `<list_of>` no longer has a `.ptype` argument for changing
  the type on the fly, as this feels incompatible with the new system
  that allows restricting both the type and size. If you really need
  this, coerce to a bare list with
  [`as.list()`](https://rdrr.io/r/base/list.html) first, then coerce
  back to a `<list_of>` using the `<list>` method of
  [`as_list_of()`](https://vctrs.r-lib.org/dev/reference/list_of.md).

- Experimental “partial” type support has been removed. This idea never
  panned out and was not widely used. The following functions have been
  removed ([\#2101](https://github.com/r-lib/vctrs/issues/2101)):

  - `is_partial()`
  - `new_partial()`
  - `partial_factor()`
  - `partial_frame()`

- The deprecated C callable for `vec_is_vector()` has been removed.

## vctrs 0.6.5

CRAN release: 2023-12-01

- Internal changes requested by CRAN around C level format strings
  ([\#1896](https://github.com/r-lib/vctrs/issues/1896)).

- Fixed tests related to changes to `dim<-()` in R-devel
  ([\#1889](https://github.com/r-lib/vctrs/issues/1889)).

## vctrs 0.6.4

CRAN release: 2023-10-12

- Fixed a performance issue with
  [`vec_c()`](https://vctrs.r-lib.org/dev/reference/vec_c.md) and ALTREP
  vectors (in particular, the new ALTREP list vectors in R-devel)
  ([\#1884](https://github.com/r-lib/vctrs/issues/1884)).

- Fixed an issue with complex vector tests related to changes in R-devel
  ([\#1883](https://github.com/r-lib/vctrs/issues/1883)).

- Added a class to the
  [`vec_locate_matches()`](https://vctrs.r-lib.org/dev/reference/vec_locate_matches.md)
  error that is thrown when an overflow would otherwise occur
  ([\#1845](https://github.com/r-lib/vctrs/issues/1845)).

- Fixed an issue with
  [`vec_rank()`](https://vctrs.r-lib.org/dev/reference/vec_rank.md) and
  0-column data frames
  ([\#1863](https://github.com/r-lib/vctrs/issues/1863)).

## vctrs 0.6.3

CRAN release: 2023-06-14

- Fixed an issue where certain ALTREP row names were being materialized
  when passed to
  [`new_data_frame()`](https://vctrs.r-lib.org/dev/reference/new_data_frame.md).
  We’ve fixed this by removing a safeguard in
  [`new_data_frame()`](https://vctrs.r-lib.org/dev/reference/new_data_frame.md)
  that performed a compatibility check when both `n` and `row.names`
  were provided. Because this is a low level function designed for
  performance, it is up to the caller to ensure these inputs are
  compatible (tidyverse/dplyr#6596).

- Fixed an issue where `vec_set_*()` used with data frames could
  accidentally return an object with the type of the proxy rather than
  the type of the original inputs
  ([\#1837](https://github.com/r-lib/vctrs/issues/1837)).

- Fixed a rare
  [`vec_locate_matches()`](https://vctrs.r-lib.org/dev/reference/vec_locate_matches.md)
  bug that could occur when using a max/min `filter`
  (tidyverse/dplyr#6835).

## vctrs 0.6.2

CRAN release: 2023-04-19

- Fixed conditional S3 registration to avoid a CRAN check NOTE that
  appears in R \>=4.3.0
  ([\#1832](https://github.com/r-lib/vctrs/issues/1832)).

- Fixed tests to maintain compatibility with the next version of waldo
  ([\#1829](https://github.com/r-lib/vctrs/issues/1829)).

## vctrs 0.6.1

CRAN release: 2023-03-22

- Fixed a test related to `c.sfc()` changes in sf 1.0-10
  ([\#1817](https://github.com/r-lib/vctrs/issues/1817)).

## vctrs 0.6.0

CRAN release: 2023-03-15

- New [`vec_run_sizes()`](https://vctrs.r-lib.org/dev/reference/runs.md)
  for computing the size of each run within a vector. It is identical to
  the `times` column from
  [`vec_unrep()`](https://vctrs.r-lib.org/dev/reference/vec-rep.md), but
  is faster if you don’t need the run key
  ([\#1210](https://github.com/r-lib/vctrs/issues/1210)).

- New `sizes` argument to
  [`vec_chop()`](https://vctrs.r-lib.org/dev/reference/vec_chop.md)
  which allows you to partition a vector using an integer vector
  describing the size of each expected slice. It is particularly useful
  in combination with
  [`vec_run_sizes()`](https://vctrs.r-lib.org/dev/reference/runs.md) and
  [`list_sizes()`](https://vctrs.r-lib.org/dev/reference/vec_size.md)
  ([\#1210](https://github.com/r-lib/vctrs/issues/1210),
  [\#1598](https://github.com/r-lib/vctrs/issues/1598)).

- New
  [`obj_is_vector()`](https://vctrs.r-lib.org/dev/reference/vector-checks.md),
  [`obj_check_vector()`](https://vctrs.r-lib.org/dev/reference/vector-checks.md),
  and
  [`vec_check_size()`](https://vctrs.r-lib.org/dev/reference/vector-checks.md)
  validation helpers. We believe these are a better approach to vector
  validation than
  [`vec_assert()`](https://vctrs.r-lib.org/dev/reference/vec_assert.md)
  and [`vec_is()`](https://vctrs.r-lib.org/dev/reference/vec_assert.md),
  which have been marked as questioning because the semantics of their
  `ptype` arguments are hard to define and can often be replaced by
  [`vec_cast()`](https://vctrs.r-lib.org/dev/reference/vec_cast.md) or a
  type predicate function like
  [`rlang::is_logical()`](https://rlang.r-lib.org/reference/type-predicates.html)
  ([\#1784](https://github.com/r-lib/vctrs/issues/1784)).

- [`vec_is_list()`](https://vctrs.r-lib.org/dev/reference/vec_is_list.md)
  and
  [`vec_check_list()`](https://vctrs.r-lib.org/dev/reference/vec_is_list.md)
  have been renamed to
  [`obj_is_list()`](https://vctrs.r-lib.org/dev/reference/obj_is_list.md)
  and
  [`obj_check_list()`](https://vctrs.r-lib.org/dev/reference/obj_is_list.md),
  in line with the new
  [`obj_is_vector()`](https://vctrs.r-lib.org/dev/reference/vector-checks.md)
  helper. The old functions have been silently deprecated, but an
  official deprecation process will start in the next vctrs release
  ([\#1803](https://github.com/r-lib/vctrs/issues/1803)).

- [`vec_locate_matches()`](https://vctrs.r-lib.org/dev/reference/vec_locate_matches.md)
  gains a new `relationship` argument that holistically handles multiple
  matches between `needles` and `haystack`. In particular,
  `relationship = "many-to-one"` replaces `multiple = "error"` and
  `multiple = "warning"`, which have been removed from the documentation
  and silently soft-deprecated. Official deprecation for those options
  will start in a future release
  ([\#1791](https://github.com/r-lib/vctrs/issues/1791)).

- [`vec_locate_matches()`](https://vctrs.r-lib.org/dev/reference/vec_locate_matches.md)
  has changed its default `needles_arg` and `haystack_arg` values from
  `""` to `"needles"` and `"haystack"`, respectively. This generally
  generates more informative error messages
  ([\#1792](https://github.com/r-lib/vctrs/issues/1792)).

- [`vec_chop()`](https://vctrs.r-lib.org/dev/reference/vec_chop.md) has
  gained empty `...` between `x` and the optional `indices` argument.
  For backwards compatibility, supplying `vec_chop(x, indices)` without
  naming `indices` still silently works, but will be deprecated in a
  future release ([\#1813](https://github.com/r-lib/vctrs/issues/1813)).

- [`vec_slice()`](https://vctrs.r-lib.org/dev/reference/vec_slice.md)
  has gained an `error_call` argument
  ([\#1785](https://github.com/r-lib/vctrs/issues/1785)).

- The `numeric_version` type from base R is now better supported in
  equality, comparison, and order based operations
  (tidyverse/dplyr#6680).

- R \>=3.5.0 is now explicitly required. This is in line with the
  tidyverse policy of supporting the [5 most recent versions of
  R](https://tidyverse.org/blog/2019/04/r-version-support/).

## vctrs 0.5.2

CRAN release: 2023-01-23

- New
  [`vec_expand_grid()`](https://vctrs.r-lib.org/dev/reference/vec_expand_grid.md),
  which is a lower level helper that is similar to
  `tidyr::expand_grid()`
  ([\#1325](https://github.com/r-lib/vctrs/issues/1325)).

- New
  [`vec_set_intersect()`](https://vctrs.r-lib.org/dev/reference/vec-set.md),
  [`vec_set_difference()`](https://vctrs.r-lib.org/dev/reference/vec-set.md),
  [`vec_set_union()`](https://vctrs.r-lib.org/dev/reference/vec-set.md),
  and
  [`vec_set_symmetric_difference()`](https://vctrs.r-lib.org/dev/reference/vec-set.md)
  which compute set operations like
  [`intersect()`](https://rdrr.io/r/base/sets.html),
  [`setdiff()`](https://rdrr.io/r/base/sets.html), and
  [`union()`](https://rdrr.io/r/base/sets.html), but the vctrs variants
  don’t strip attributes and work with data frames
  ([\#1755](https://github.com/r-lib/vctrs/issues/1755),
  [\#1765](https://github.com/r-lib/vctrs/issues/1765)).

- [`vec_identify_runs()`](https://vctrs.r-lib.org/dev/reference/runs.md)
  is now faster when used with data frames
  ([\#1684](https://github.com/r-lib/vctrs/issues/1684)).

- The maximum load factor of the internal dictionary was reduced from
  77% to 50%, which improves performance of functions like
  [`vec_match()`](https://vctrs.r-lib.org/dev/reference/vec_match.md),
  [`vec_set_intersect()`](https://vctrs.r-lib.org/dev/reference/vec-set.md),
  and
  [`vec_unique()`](https://vctrs.r-lib.org/dev/reference/vec_unique.md)
  in some cases ([\#1760](https://github.com/r-lib/vctrs/issues/1760)).

- Fixed a bug with the internal
  [`vec_order_radix()`](https://vctrs.r-lib.org/dev/reference/order-radix.md)
  function related to matrix columns
  ([\#1753](https://github.com/r-lib/vctrs/issues/1753)).

## vctrs 0.5.1

CRAN release: 2022-11-16

- Fix for CRAN checks.

## vctrs 0.5.0

CRAN release: 2022-10-21

- vctrs is now compliant with `-Wstrict-prototypes` as requested by CRAN
  ([\#1729](https://github.com/r-lib/vctrs/issues/1729)).

- [`vec_ptype2()`](https://vctrs.r-lib.org/dev/reference/vec_ptype2.md)
  now consistently falls back to bare data frame in case of incompatible
  data frame subclasses. This is part of a general move towards relaxed
  coercion rules.

- Common type and cast errors now inherit from `"vctrs_error_ptype2"`
  and `"vctrs_error_cast"` respectively. They are still both subclasses
  from `"vctrs_error_incompatible_type"` (which used to be their most
  specific class and is now a parent class).

- New
  [`list_all_size()`](https://vctrs.r-lib.org/dev/reference/obj_is_list.md)
  and
  [`list_check_all_size()`](https://vctrs.r-lib.org/dev/reference/obj_is_list.md)
  to quickly determine if a list contains elements of a particular
  `size` ([\#1582](https://github.com/r-lib/vctrs/issues/1582)).

- [`list_unchop()`](https://vctrs.r-lib.org/dev/reference/list_unchop.md)
  has gained empty `...` to force optional arguments to be named
  ([\#1715](https://github.com/r-lib/vctrs/issues/1715)).

- `vec_rep_each(times = 0)` now works correctly with logical vectors
  that are considered unspecified and with named vectors
  ([\#1673](https://github.com/r-lib/vctrs/issues/1673)).

- [`list_of()`](https://vctrs.r-lib.org/dev/reference/list_of.md) was
  relaxed to make it easier to combine. It is now coercible with
  [`list()`](https://rdrr.io/r/base/list.html)
  ([\#1161](https://github.com/r-lib/vctrs/issues/1161)). When
  incompatible
  [`list_of()`](https://vctrs.r-lib.org/dev/reference/list_of.md) types
  are combined, the result is now a bare
  [`list()`](https://rdrr.io/r/base/list.html).

  Following this change, the role of
  [`list_of()`](https://vctrs.r-lib.org/dev/reference/list_of.md) is
  mainly to carry type information for potential optimisations, rather
  than to guarantee a certain type throughout an analysis.

- `validate_list_of()` has been removed. It hasn’t proven to be
  practically useful, and isn’t used by any packages on CRAN
  ([\#1697](https://github.com/r-lib/vctrs/issues/1697)).

- Directed calls to
  [`vec_c()`](https://vctrs.r-lib.org/dev/reference/vec_c.md), like
  `vec_c(.ptype = <type>)`, now mention the position of the problematic
  argument when there are cast errors
  ([\#1690](https://github.com/r-lib/vctrs/issues/1690)).

- [`list_unchop()`](https://vctrs.r-lib.org/dev/reference/list_unchop.md)
  no longer drops names in some cases when `indices` were supplied
  ([\#1689](https://github.com/r-lib/vctrs/issues/1689)).

- `"unique_quiet"` and `"universal_quiet"` are newly accepted by
  `vec_as_names(repair =)` and `vec_names2(repair =)`. These options
  exist to help users who call these functions indirectly, via another
  function which only exposes `repair` but not `quiet`. Specifying
  `repair = "unique_quiet"` is like specifying
  `repair = "unique", quiet = TRUE`. When the `"*_quiet"` options are
  used, any setting of `quiet` is silently overridden
  ([@jennybc](https://github.com/jennybc),
  [\#1629](https://github.com/r-lib/vctrs/issues/1629)).

  `"unique_quiet"` and `"universal_quiet"` are also newly accepted for
  the name repair argument of several other functions that do not expose
  a `quiet` argument:
  [`data_frame()`](https://vctrs.r-lib.org/dev/reference/data_frame.md),
  [`df_list()`](https://vctrs.r-lib.org/dev/reference/df_list.md),
  [`vec_c()`](https://vctrs.r-lib.org/dev/reference/vec_c.md),
  [`list_unchop()`](https://vctrs.r-lib.org/dev/reference/list_unchop.md),
  [`vec_interleave()`](https://vctrs.r-lib.org/dev/reference/vec_interleave.md),
  [`vec_rbind()`](https://vctrs.r-lib.org/dev/reference/vec_bind.md),
  and [`vec_cbind()`](https://vctrs.r-lib.org/dev/reference/vec_bind.md)
  ([@jennybc](https://github.com/jennybc),
  [\#1716](https://github.com/r-lib/vctrs/issues/1716)).

- [`list_unchop()`](https://vctrs.r-lib.org/dev/reference/list_unchop.md)
  has gained `error_call` and `error_arg` arguments
  ([\#1641](https://github.com/r-lib/vctrs/issues/1641),
  [\#1692](https://github.com/r-lib/vctrs/issues/1692)).

- [`vec_c()`](https://vctrs.r-lib.org/dev/reference/vec_c.md) has gained
  `.error_call` and `.error_arg` arguments
  ([\#1641](https://github.com/r-lib/vctrs/issues/1641),
  [\#1692](https://github.com/r-lib/vctrs/issues/1692)).

- Improved the performance of list-of common type methods
  ([\#1686](https://github.com/r-lib/vctrs/issues/1686),
  [\#875](https://github.com/r-lib/vctrs/issues/875)).

- The list-of method for
  [`as_list_of()`](https://vctrs.r-lib.org/dev/reference/list_of.md) now
  places the optional `.ptype` argument after the `...`
  ([\#1686](https://github.com/r-lib/vctrs/issues/1686)).

- [`vec_rbind()`](https://vctrs.r-lib.org/dev/reference/vec_bind.md) now
  applies [`base::c()`](https://rdrr.io/r/base/c.html) fallback
  recursively within packed df-cols
  ([\#1331](https://github.com/r-lib/vctrs/issues/1331),
  [\#1462](https://github.com/r-lib/vctrs/issues/1462),
  [\#1640](https://github.com/r-lib/vctrs/issues/1640)).

- [`vec_c()`](https://vctrs.r-lib.org/dev/reference/vec_c.md),
  [`vec_unchop()`](https://vctrs.r-lib.org/dev/reference/vec_unchop.md),
  and [`vec_rbind()`](https://vctrs.r-lib.org/dev/reference/vec_bind.md)
  now proxy and restore recursively
  ([\#1107](https://github.com/r-lib/vctrs/issues/1107)). This prevents
  [`vec_restore()`](https://vctrs.r-lib.org/dev/reference/vec_proxy.md)
  from being called with partially filled vectors and improves
  performance ([\#1217](https://github.com/r-lib/vctrs/issues/1217),
  [\#1496](https://github.com/r-lib/vctrs/issues/1496)).

- New
  [`vec_any_missing()`](https://vctrs.r-lib.org/dev/reference/missing.md)
  for quickly determining if a vector has any missing values
  ([\#1672](https://github.com/r-lib/vctrs/issues/1672)).

- [`vec_equal_na()`](https://vctrs.r-lib.org/dev/reference/vec_equal_na.md)
  has been renamed to
  [`vec_detect_missing()`](https://vctrs.r-lib.org/dev/reference/missing.md)
  to align better with vctrs naming conventions.
  [`vec_equal_na()`](https://vctrs.r-lib.org/dev/reference/vec_equal_na.md)
  will stick around for a few minor versions, but has been formally
  soft-deprecated
  ([\#1672](https://github.com/r-lib/vctrs/issues/1672)).

- `vec_c(outer = c(inner = 1))` now produces correct error messages
  ([\#522](https://github.com/r-lib/vctrs/issues/522)).

- If a data frame is returned as the proxy from
  [`vec_proxy_equal()`](https://vctrs.r-lib.org/dev/reference/vec_proxy_equal.md),
  [`vec_proxy_compare()`](https://vctrs.r-lib.org/dev/reference/vec_proxy_compare.md),
  or
  [`vec_proxy_order()`](https://vctrs.r-lib.org/dev/reference/vec_proxy_compare.md),
  then the corresponding proxy function is now automatically applied
  recursively along all of the columns. Additionally, packed data frame
  columns will be unpacked, and 1 column data frames will be unwrapped.
  This ensures that the simplest possible types are provided to the
  native C algorithms, improving both correctness and performance
  ([\#1664](https://github.com/r-lib/vctrs/issues/1664)).

- When used with record vectors,
  [`vec_proxy_compare()`](https://vctrs.r-lib.org/dev/reference/vec_proxy_compare.md)
  and
  [`vec_proxy_order()`](https://vctrs.r-lib.org/dev/reference/vec_proxy_compare.md)
  now call the correct proxy function while recursing over the fields
  ([\#1664](https://github.com/r-lib/vctrs/issues/1664)).

- The experimental function `vec_list_cast()` has been removed from the
  package ([\#1382](https://github.com/r-lib/vctrs/issues/1382)).

- Native classes like dates and datetimes now accept dimensions
  ([\#1290](https://github.com/r-lib/vctrs/issues/1290),
  [\#1329](https://github.com/r-lib/vctrs/issues/1329)).

- [`vec_compare()`](https://vctrs.r-lib.org/dev/reference/vec_compare.md)
  now throws a more informative error when attempting to compare complex
  vectors ([\#1655](https://github.com/r-lib/vctrs/issues/1655)).

- [`vec_rep()`](https://vctrs.r-lib.org/dev/reference/vec-rep.md) and
  friends gain `error_call`, `x_arg`, and `times_arg` arguments so they
  can be embedded in frontends
  ([\#1303](https://github.com/r-lib/vctrs/issues/1303)).

- Record vectors now fail as expected when indexed along dimensions
  greater than 1 ([\#1295](https://github.com/r-lib/vctrs/issues/1295)).

- [`vec_order()`](https://vctrs.r-lib.org/dev/reference/vec_order.md)
  and [`vec_sort()`](https://vctrs.r-lib.org/dev/reference/vec_order.md)
  now have `...` between the required and optional arguments to make
  them easier to extend
  ([\#1647](https://github.com/r-lib/vctrs/issues/1647)).

- S3 vignette was extended to show how to make the polynomial class
  atomic instead of a list
  ([\#1030](https://github.com/r-lib/vctrs/issues/1030)).

- The experimental `n` argument of
  [`vec_restore()`](https://vctrs.r-lib.org/dev/reference/vec_proxy.md)
  has been removed. It was only used to inform on the size of data
  frames in case a bare list is restored. It is now expected that bare
  lists be initialised to data frame so that the size is carried through
  row attributes. This makes the generic simpler and fixes some
  performance issues
  ([\#650](https://github.com/r-lib/vctrs/issues/650)).

- The [`anyNA()`](https://rdrr.io/r/base/NA.html) method for
  `vctrs_vctr` (and thus `vctrs_list_of`) now supports the `recursive`
  argument ([\#1278](https://github.com/r-lib/vctrs/issues/1278)).

- [`vec_as_location()`](https://vctrs.r-lib.org/dev/reference/vec_as_location.md)
  and
  [`num_as_location()`](https://vctrs.r-lib.org/dev/reference/vec_as_location.md)
  have gained a `missing = "remove"` option
  ([\#1595](https://github.com/r-lib/vctrs/issues/1595)).

- [`vec_as_location()`](https://vctrs.r-lib.org/dev/reference/vec_as_location.md)
  no longer matches `NA_character_` and `""` indices if those invalid
  names appear in `names`
  ([\#1489](https://github.com/r-lib/vctrs/issues/1489)).

- [`vec_unchop()`](https://vctrs.r-lib.org/dev/reference/vec_unchop.md)
  has been renamed to
  [`list_unchop()`](https://vctrs.r-lib.org/dev/reference/list_unchop.md)
  to better indicate that it requires list input.
  [`vec_unchop()`](https://vctrs.r-lib.org/dev/reference/vec_unchop.md)
  will stick around for a few minor versions, but has been formally
  soft-deprecated
  ([\#1209](https://github.com/r-lib/vctrs/issues/1209)).

- Lossy cast errors during scalar subscript validation now have the
  correct message
  ([\#1606](https://github.com/r-lib/vctrs/issues/1606)).

- Fixed confusing error message with logical `[[` subscripts
  ([\#1608](https://github.com/r-lib/vctrs/issues/1608)).

- New [`vec_rank()`](https://vctrs.r-lib.org/dev/reference/vec_rank.md)
  to compute various types of sample ranks
  ([\#1600](https://github.com/r-lib/vctrs/issues/1600)).

- [`num_as_location()`](https://vctrs.r-lib.org/dev/reference/vec_as_location.md)
  now throws the right error when there are out-of-bounds negative
  values and `oob = "extend"` and `negative = "ignore"` are set
  ([\#1614](https://github.com/r-lib/vctrs/issues/1614),
  [\#1630](https://github.com/r-lib/vctrs/issues/1630)).

- [`num_as_location()`](https://vctrs.r-lib.org/dev/reference/vec_as_location.md)
  now works correctly when a combination of `zero = "error"` and
  `negative = "invert"` are used
  ([\#1612](https://github.com/r-lib/vctrs/issues/1612)).

- [`data_frame()`](https://vctrs.r-lib.org/dev/reference/data_frame.md)
  and [`df_list()`](https://vctrs.r-lib.org/dev/reference/df_list.md)
  have gained `.error_call` arguments
  ([\#1610](https://github.com/r-lib/vctrs/issues/1610)).

- [`vec_locate_matches()`](https://vctrs.r-lib.org/dev/reference/vec_locate_matches.md)
  has gained an `error_call` argument
  ([\#1611](https://github.com/r-lib/vctrs/issues/1611)).

- `"select"` and `"relocate"` have been added as valid subscript actions
  to support tidyselect and dplyr
  ([\#1596](https://github.com/r-lib/vctrs/issues/1596)).

- [`num_as_location()`](https://vctrs.r-lib.org/dev/reference/vec_as_location.md)
  has a new `oob = "remove"` argument to remove out-of-bounds locations
  ([\#1595](https://github.com/r-lib/vctrs/issues/1595)).

- [`vec_rbind()`](https://vctrs.r-lib.org/dev/reference/vec_bind.md) and
  [`vec_cbind()`](https://vctrs.r-lib.org/dev/reference/vec_bind.md) now
  have `.error_call` arguments
  ([\#1597](https://github.com/r-lib/vctrs/issues/1597)).

- [`df_list()`](https://vctrs.r-lib.org/dev/reference/df_list.md) has
  gained a new `.unpack` argument to optionally disable data frame
  unpacking ([\#1616](https://github.com/r-lib/vctrs/issues/1616)).

- `vec_check_list(arg = "")` now throws the correct error
  ([\#1604](https://github.com/r-lib/vctrs/issues/1604)).

- The `difftime` to `difftime`
  [`vec_cast()`](https://vctrs.r-lib.org/dev/reference/vec_cast.md)
  method now standardizes the internal storage type to double, catching
  potentially corrupt integer storage `difftime` vectors
  ([\#1602](https://github.com/r-lib/vctrs/issues/1602)).

- [`vec_as_location2()`](https://vctrs.r-lib.org/dev/reference/vec_as_location.md)
  and
  [`vec_as_subscript2()`](https://vctrs.r-lib.org/dev/reference/vec_as_subscript.md)
  more correctly utilize their `call` arguments
  ([\#1605](https://github.com/r-lib/vctrs/issues/1605)).

- `vec_count(sort = "count")` now uses a stable sorting method. This
  ensures that different keys with the same count are sorted in the
  order that they originally appeared in
  ([\#1588](https://github.com/r-lib/vctrs/issues/1588)).

- Lossy cast error conditions now show the correct message when
  [`conditionMessage()`](https://rdrr.io/r/base/conditions.html) is
  called on them ([\#1592](https://github.com/r-lib/vctrs/issues/1592)).

- Fixed inconsistent reporting of conflicting inputs in
  [`vec_ptype_common()`](https://vctrs.r-lib.org/dev/reference/vec_ptype.md)
  ([\#1570](https://github.com/r-lib/vctrs/issues/1570)).

- [`vec_ptype_abbr()`](https://vctrs.r-lib.org/dev/reference/vec_ptype_full.md)
  and
  [`vec_ptype_full()`](https://vctrs.r-lib.org/dev/reference/vec_ptype_full.md)
  now suffix 1d arrays with `[1d]`.

- [`vec_ptype_abbr()`](https://vctrs.r-lib.org/dev/reference/vec_ptype_full.md)
  and
  [`vec_ptype_full()`](https://vctrs.r-lib.org/dev/reference/vec_ptype_full.md)
  methods are no longer inherited
  ([\#1549](https://github.com/r-lib/vctrs/issues/1549)).

- [`vec_cast()`](https://vctrs.r-lib.org/dev/reference/vec_cast.md) now
  throws the correct error when attempting to cast a subclassed data
  frame to a non-data frame type
  ([\#1568](https://github.com/r-lib/vctrs/issues/1568)).

- [`vec_locate_matches()`](https://vctrs.r-lib.org/dev/reference/vec_locate_matches.md)
  now uses a more conservative heuristic when taking the joint ordering
  proxy. This allows it to work correctly with sf’s sfc vectors and the
  classes from the bignum package
  ([\#1558](https://github.com/r-lib/vctrs/issues/1558)).

- An sfc method for
  [`vec_proxy_order()`](https://vctrs.r-lib.org/dev/reference/vec_proxy_compare.md)
  was added to better support the sf package. These vectors are
  generally treated like list-columns even though they don’t explicitly
  have a `"list"` class, and the
  [`vec_proxy_order()`](https://vctrs.r-lib.org/dev/reference/vec_proxy_compare.md)
  method now forwards to the list method to reflect that
  ([\#1558](https://github.com/r-lib/vctrs/issues/1558)).

- [`vec_proxy_compare()`](https://vctrs.r-lib.org/dev/reference/vec_proxy_compare.md)
  now works correctly for raw vectors wrapped in
  [`I()`](https://rdrr.io/r/base/AsIs.html).
  [`vec_proxy_order()`](https://vctrs.r-lib.org/dev/reference/vec_proxy_compare.md)
  now works correctly for raw and list vectors wrapped in
  [`I()`](https://rdrr.io/r/base/AsIs.html)
  ([\#1557](https://github.com/r-lib/vctrs/issues/1557)).

## vctrs 0.4.2

CRAN release: 2022-09-29

- HTML documentation fixes for CRAN checks.

## vctrs 0.4.1

CRAN release: 2022-04-13

- OOB errors with [`character()`](https://rdrr.io/r/base/character.html)
  indexes use “that don’t exist” instead of “past the end”
  ([\#1543](https://github.com/r-lib/vctrs/issues/1543)).

- Fixed memory protection issues related to common type determination
  ([\#1551](https://github.com/r-lib/vctrs/issues/1551),
  tidyverse/tidyr#1348).

## vctrs 0.4.0

CRAN release: 2022-03-30

- New experimental
  [`vec_locate_sorted_groups()`](https://vctrs.r-lib.org/dev/reference/vec_locate_sorted_groups.md)
  for returning the locations of groups in sorted order. This is
  equivalent to, but faster than, calling
  [`vec_group_loc()`](https://vctrs.r-lib.org/dev/reference/vec_group.md)
  and then sorting by the `key` column of the result.

- New experimental
  [`vec_locate_matches()`](https://vctrs.r-lib.org/dev/reference/vec_locate_matches.md)
  for locating where each observation in one vector matches one or more
  observations in another vector. It is similar to
  [`vec_match()`](https://vctrs.r-lib.org/dev/reference/vec_match.md),
  but returns all matches by default (rather than just the first), and
  can match on binary conditions other than equality. The algorithm is
  inspired by data.table’s very fast binary merge procedure.

- The
  [`vec_proxy_equal()`](https://vctrs.r-lib.org/dev/reference/vec_proxy_equal.md),
  [`vec_proxy_compare()`](https://vctrs.r-lib.org/dev/reference/vec_proxy_compare.md),
  and
  [`vec_proxy_order()`](https://vctrs.r-lib.org/dev/reference/vec_proxy_compare.md)
  methods for `vctrs_rcrd` are now applied recursively over the fields
  ([\#1503](https://github.com/r-lib/vctrs/issues/1503)).

- Lossy cast errors now inherit from incompatible type errors.

- [`vec_is_list()`](https://vctrs.r-lib.org/dev/reference/vec_is_list.md)
  now returns `TRUE` for `AsIs` lists
  ([\#1463](https://github.com/r-lib/vctrs/issues/1463)).

- [`vec_assert()`](https://vctrs.r-lib.org/dev/reference/vec_assert.md),
  [`vec_ptype2()`](https://vctrs.r-lib.org/dev/reference/vec_ptype2.md),
  [`vec_cast()`](https://vctrs.r-lib.org/dev/reference/vec_cast.md), and
  [`vec_as_location()`](https://vctrs.r-lib.org/dev/reference/vec_as_location.md)
  now use
  [`caller_arg()`](https://rlang.r-lib.org/reference/caller_arg.html) to
  infer a default `arg` value from the caller.

  This may result in unhelpful arguments being mentioned in error
  messages. In general, you should consider snapshotting vctrs error
  messages thrown in your package and supply `arg` and `call` arguments
  if the error context is not adequately reported to your users.

- [`vec_ptype_common()`](https://vctrs.r-lib.org/dev/reference/vec_ptype.md),
  [`vec_cast_common()`](https://vctrs.r-lib.org/dev/reference/vec_cast.md),
  [`vec_size_common()`](https://vctrs.r-lib.org/dev/reference/vec_size.md),
  and
  [`vec_recycle_common()`](https://vctrs.r-lib.org/dev/reference/vec_recycle.md)
  gain `call` and `arg` arguments for specifying an error context.

- [`vec_compare()`](https://vctrs.r-lib.org/dev/reference/vec_compare.md)
  can now compare zero column data frames
  ([\#1500](https://github.com/r-lib/vctrs/issues/1500)).

- [`new_data_frame()`](https://vctrs.r-lib.org/dev/reference/new_data_frame.md)
  now errors on negative and missing `n` values
  ([\#1477](https://github.com/r-lib/vctrs/issues/1477)).

- [`vec_order()`](https://vctrs.r-lib.org/dev/reference/vec_order.md)
  now correctly orders zero column data frames
  ([\#1499](https://github.com/r-lib/vctrs/issues/1499)).

- vctrs now depends on cli to help with error message generation.

- New
  [`vec_check_list()`](https://vctrs.r-lib.org/dev/reference/vec_is_list.md)
  and
  [`list_check_all_vectors()`](https://vctrs.r-lib.org/dev/reference/obj_is_list.md)
  input checkers, and an accompanying
  [`list_all_vectors()`](https://vctrs.r-lib.org/dev/reference/obj_is_list.md)
  predicate.

- New
  [`vec_interleave()`](https://vctrs.r-lib.org/dev/reference/vec_interleave.md)
  for combining multiple vectors together, interleaving their elements
  in the process ([\#1396](https://github.com/r-lib/vctrs/issues/1396)).

- `vec_equal_na(NULL)` now returns `logical(0)` rather than erroring
  ([\#1494](https://github.com/r-lib/vctrs/issues/1494)).

- `vec_as_location(missing = "error")` now fails with `NA` and
  `NA_character_` in addition to `NA_integer_`
  ([\#1420](https://github.com/r-lib/vctrs/issues/1420),
  [@krlmlr](https://github.com/krlmlr)).

- Starting with rlang 1.0.0, errors are displayed with the contextual
  function call. Several vctrs operations gain a `call` argument that
  makes it possible to report the correct context in error messages.
  This concerns:

  - [`vec_cast()`](https://vctrs.r-lib.org/dev/reference/vec_cast.md)
    and
    [`vec_ptype2()`](https://vctrs.r-lib.org/dev/reference/vec_ptype2.md)
  - [`vec_default_cast()`](https://vctrs.r-lib.org/dev/reference/vec_default_ptype2.md)
    and
    [`vec_default_ptype2()`](https://vctrs.r-lib.org/dev/reference/vec_default_ptype2.md)
  - [`vec_assert()`](https://vctrs.r-lib.org/dev/reference/vec_assert.md)
  - [`vec_as_names()`](https://vctrs.r-lib.org/dev/reference/vec_as_names.md)
  - `stop_` constructors like
    [`stop_incompatible_type()`](https://vctrs.r-lib.org/dev/reference/vctrs-conditions.md)

  Note that default
  [`vec_cast()`](https://vctrs.r-lib.org/dev/reference/vec_cast.md) and
  [`vec_ptype2()`](https://vctrs.r-lib.org/dev/reference/vec_ptype2.md)
  methods automatically support this if they pass `...` to the
  corresponding `vec_default_` functions. If you throw a non-internal
  error from a non-default method, add a `call = caller_env()` argument
  in the method and pass it to
  [`rlang::abort()`](https://rlang.r-lib.org/reference/abort.html).

- If `NA_character_` is specified as a name for `vctrs_vctr` objects, it
  is now automatically repaired to `""`
  ([\#780](https://github.com/r-lib/vctrs/issues/780)).

- `""` is now an allowed name for `vctrs_vctr` objects and all its
  subclasses (`vctrs_list_of` in particular)
  ([\#780](https://github.com/r-lib/vctrs/issues/780)).

- [`list_of()`](https://vctrs.r-lib.org/dev/reference/list_of.md) is now
  much faster when many values are provided.

- [`vec_as_location()`](https://vctrs.r-lib.org/dev/reference/vec_as_location.md)
  evaluates `arg` only in case of error, for performance
  ([\#1150](https://github.com/r-lib/vctrs/issues/1150),
  [@krlmlr](https://github.com/krlmlr)).

- `levels.vctrs_vctr()` now returns `NULL` instead of failing
  ([\#1186](https://github.com/r-lib/vctrs/issues/1186),
  [@krlmlr](https://github.com/krlmlr)).

- [`vec_assert()`](https://vctrs.r-lib.org/dev/reference/vec_assert.md)
  produces a more informative error when `size` is invalid
  ([\#1470](https://github.com/r-lib/vctrs/issues/1470)).

- [`vec_duplicate_detect()`](https://vctrs.r-lib.org/dev/reference/vec_duplicate.md)
  is a bit faster when there are many unique values.

- [`vec_proxy_order()`](https://vctrs.r-lib.org/dev/reference/vec_proxy_compare.md)
  is described in `vignette("s3-vectors")`
  ([\#1373](https://github.com/r-lib/vctrs/issues/1373),
  [@krlmlr](https://github.com/krlmlr)).

- [`vec_chop()`](https://vctrs.r-lib.org/dev/reference/vec_chop.md) now
  materializes ALTREP vectors before chopping, which is more efficient
  than creating many small ALTREP pieces
  ([\#1450](https://github.com/r-lib/vctrs/issues/1450)).

- New
  [`list_drop_empty()`](https://vctrs.r-lib.org/dev/reference/list_drop_empty.md)
  for removing empty elements from a list
  ([\#1395](https://github.com/r-lib/vctrs/issues/1395)).

- [`list_sizes()`](https://vctrs.r-lib.org/dev/reference/vec_size.md)
  now propagates the names of the list onto the result.

- Name repair messages are now signaled by
  [`rlang::names_inform_repair()`](https://rlang.r-lib.org/reference/names_inform_repair.html).
  This means that the messages are now sent to stdout by default rather
  than to stderr, resulting in prettier messages. Additionally, name
  repair messages can now be silenced through the global option
  `rlib_name_repair_verbosity`, which is useful for testing purposes.
  See
  [`?names_inform_repair`](https://rlang.r-lib.org/reference/names_inform_repair.html)
  for more information
  ([\#1429](https://github.com/r-lib/vctrs/issues/1429)).

- `vctrs_vctr` methods for
  [`na.omit()`](https://rdrr.io/r/stats/na.fail.html),
  [`na.exclude()`](https://rdrr.io/r/stats/na.fail.html), and
  [`na.fail()`](https://rdrr.io/r/stats/na.fail.html) have been added
  ([\#1413](https://github.com/r-lib/vctrs/issues/1413)).

- [`vec_init()`](https://vctrs.r-lib.org/dev/reference/vec_init.md) is
  now slightly faster
  ([\#1423](https://github.com/r-lib/vctrs/issues/1423)).

- [`vec_set_names()`](https://vctrs.r-lib.org/dev/reference/vec_names.md)
  no longer corrupts `vctrs_rcrd` types
  ([\#1419](https://github.com/r-lib/vctrs/issues/1419)).

- [`vec_detect_complete()`](https://vctrs.r-lib.org/dev/reference/vec_detect_complete.md)
  now computes completeness for `vctrs_rcrd` types in the same way as
  data frames, which means that if any field is missing, the entire
  record is considered incomplete
  ([\#1386](https://github.com/r-lib/vctrs/issues/1386)).

- The `na_value` argument of
  [`vec_order()`](https://vctrs.r-lib.org/dev/reference/vec_order.md)
  and [`vec_sort()`](https://vctrs.r-lib.org/dev/reference/vec_order.md)
  now correctly respect missing values in lists
  ([\#1401](https://github.com/r-lib/vctrs/issues/1401)).

- [`vec_rep()`](https://vctrs.r-lib.org/dev/reference/vec-rep.md) and
  [`vec_rep_each()`](https://vctrs.r-lib.org/dev/reference/vec-rep.md)
  are much faster for `times = 0` and `times = 1`
  ([@mgirlich](https://github.com/mgirlich),
  [\#1392](https://github.com/r-lib/vctrs/issues/1392)).

- [`vec_equal_na()`](https://vctrs.r-lib.org/dev/reference/vec_equal_na.md)
  and
  [`vec_fill_missing()`](https://vctrs.r-lib.org/dev/reference/vec_fill_missing.md)
  now work with integer64 vectors
  ([\#1304](https://github.com/r-lib/vctrs/issues/1304)).

- The [`xtfrm()`](https://rdrr.io/r/base/xtfrm.html) method for
  vctrs_vctr objects no longer accidentally breaks ties
  ([\#1354](https://github.com/r-lib/vctrs/issues/1354)).

- [`min()`](https://rdrr.io/r/base/Extremes.html),
  [`max()`](https://rdrr.io/r/base/Extremes.html) and
  [`range()`](https://rdrr.io/r/base/range.html) no longer throw an
  error if `na.rm = TRUE` is set and all values are `NA`
  ([@gorcha](https://github.com/gorcha),
  [\#1357](https://github.com/r-lib/vctrs/issues/1357)). In this case,
  and where an empty input is given, it will return `Inf`/`-Inf`, or
  `NA` if `Inf` can’t be cast to the input type.

- [`vec_group_loc()`](https://vctrs.r-lib.org/dev/reference/vec_group.md),
  used for grouping in dplyr, now correctly handles vectors with
  billions of elements (up to `.Machine$integer.max`)
  ([\#1133](https://github.com/r-lib/vctrs/issues/1133)).

## vctrs 0.3.8

CRAN release: 2021-04-29

- Compatibility with next version of rlang.

## vctrs 0.3.7

CRAN release: 2021-03-29

- [`vec_ptype_abbr()`](https://vctrs.r-lib.org/dev/reference/vec_ptype_full.md)
  gains arguments to control whether to indicate named vectors with a
  prefix (`prefix_named`) and indicate shaped vectors with a suffix
  (`suffix_shape`) ([\#781](https://github.com/r-lib/vctrs/issues/781),
  [@krlmlr](https://github.com/krlmlr)).

- [`vec_ptype()`](https://vctrs.r-lib.org/dev/reference/vec_ptype.md) is
  now an optional *performance* generic. It is not necessary to
  implement, but if your class has a static prototype, you might
  consider implementing a custom
  [`vec_ptype()`](https://vctrs.r-lib.org/dev/reference/vec_ptype.md)
  method that returns a constant to improve performance in some cases
  (such as common type imputation).

- New
  [`vec_detect_complete()`](https://vctrs.r-lib.org/dev/reference/vec_detect_complete.md),
  inspired by
  [`stats::complete.cases()`](https://rdrr.io/r/stats/complete.cases.html).
  For most vectors, this is identical to `!vec_equal_na()`. For data
  frames and matrices, this detects rows that only contain non-missing
  values.

- [`vec_order()`](https://vctrs.r-lib.org/dev/reference/vec_order.md)
  can now order complex vectors
  ([\#1330](https://github.com/r-lib/vctrs/issues/1330)).

- Removed dependency on digest in favor of
  [`rlang::hash()`](https://rlang.r-lib.org/reference/hash.html).

- Fixed an issue where `vctrs_rcrd` objects were not being proxied
  correctly when used as a data frame column
  ([\#1318](https://github.com/r-lib/vctrs/issues/1318)).

- `register_s3()` is now licensed with the “unlicense” which makes it
  very clear that it’s fine to copy and paste into your own package
  ([@maxheld83](https://github.com/maxheld83),
  [\#1254](https://github.com/r-lib/vctrs/issues/1254)).

## vctrs 0.3.6

CRAN release: 2020-12-17

- Fixed an issue with tibble 3.0.0 where removing column names with
  `names(x) <- NULL` is now deprecated
  ([\#1298](https://github.com/r-lib/vctrs/issues/1298)).

- Fixed a GCC 11 issue revealed by CRAN checks.

## vctrs 0.3.5

CRAN release: 2020-11-17

- New experimental
  [`vec_fill_missing()`](https://vctrs.r-lib.org/dev/reference/vec_fill_missing.md)
  for filling in missing values with the previous or following value. It
  is similar to `tidyr::fill()`, but also works with data frames and has
  an additional `max_fill` argument to limit the number of sequential
  missing values to fill.

- New [`vec_unrep()`](https://vctrs.r-lib.org/dev/reference/vec-rep.md)
  to compress a vector with repeated values. It is very similar to run
  length encoding, and works nicely alongside
  [`vec_rep_each()`](https://vctrs.r-lib.org/dev/reference/vec-rep.md)
  as a way to invert the compression.

- [`vec_cbind()`](https://vctrs.r-lib.org/dev/reference/vec_bind.md)
  with only empty data frames now preserves the common size of the
  inputs in the result
  ([\#1281](https://github.com/r-lib/vctrs/issues/1281)).

- [`vec_c()`](https://vctrs.r-lib.org/dev/reference/vec_c.md) now
  correctly returns a named result with named empty inputs
  ([\#1263](https://github.com/r-lib/vctrs/issues/1263)).

- vctrs has been relicensed as MIT
  ([\#1259](https://github.com/r-lib/vctrs/issues/1259)).

- Functions that make comparisons within a single vector, such as
  [`vec_unique()`](https://vctrs.r-lib.org/dev/reference/vec_unique.md),
  or between two vectors, such as
  [`vec_match()`](https://vctrs.r-lib.org/dev/reference/vec_match.md),
  now convert all character input to UTF-8 before making comparisons
  ([\#1246](https://github.com/r-lib/vctrs/issues/1246)).

- New
  [`vec_identify_runs()`](https://vctrs.r-lib.org/dev/reference/runs.md)
  which returns a vector of identifiers for the elements of `x` that
  indicate which run of repeated values they fall in
  ([\#1081](https://github.com/r-lib/vctrs/issues/1081)).

- Fixed an encoding translation bug with lists containing data frames
  which have columns where
  [`vec_size()`](https://vctrs.r-lib.org/dev/reference/vec_size.md) is
  different from the low level `Rf_length()`
  ([\#1233](https://github.com/r-lib/vctrs/issues/1233)).

## vctrs 0.3.4

CRAN release: 2020-08-29

- Fixed a GCC sanitiser error revealed by CRAN checks.

## vctrs 0.3.3

CRAN release: 2020-08-27

- The `table` class is now implemented as a wrapper type that delegates
  its coercion methods. It used to be restricted to integer tables
  ([\#1190](https://github.com/r-lib/vctrs/issues/1190)).

- Named one-dimensional arrays now behave consistently with simple
  vectors in
  [`vec_names()`](https://vctrs.r-lib.org/dev/reference/vec_names.md)
  and
  [`vec_rbind()`](https://vctrs.r-lib.org/dev/reference/vec_bind.md).

- [`new_rcrd()`](https://vctrs.r-lib.org/dev/reference/new_rcrd.md) now
  uses [`df_list()`](https://vctrs.r-lib.org/dev/reference/df_list.md)
  to validate the fields. This makes it more flexible as the fields can
  now be of any type supported by vctrs, including data frames.

- Thanks to the previous change the `[[` method of records now preserves
  list fields ([\#1205](https://github.com/r-lib/vctrs/issues/1205)).

- [`vec_data()`](https://vctrs.r-lib.org/dev/reference/vec_data.md) now
  preserves data frames. This is consistent with the notion that data
  frames are a primitive vector type in vctrs. This shouldn’t affect
  code that uses `[[` and
  [`length()`](https://rdrr.io/r/base/length.html) to manipulate the
  data. On the other hand, the vctrs primitives like
  [`vec_slice()`](https://vctrs.r-lib.org/dev/reference/vec_slice.md)
  will now operate rowwise when
  [`vec_data()`](https://vctrs.r-lib.org/dev/reference/vec_data.md)
  returns a data frame.

- `outer` is now passed unrecycled to name specifications. Instead, the
  return value is recycled
  ([\#1099](https://github.com/r-lib/vctrs/issues/1099)).

- Name specifications can now return `NULL`. The names vector will only
  be allocated if the spec function returns non-`NULL` during the
  concatenation. This makes it possible to ignore outer names without
  having to create an empty names vector when there are no inner names:

      zap_outer_spec <- function(outer, inner) if (is_character(inner)) inner

      # `NULL` names rather than a vector of ""
      names(vec_c(a = 1:2, .name_spec = zap_outer_spec))
      #> NULL

      # Names are allocated when inner names exist
      names(vec_c(a = 1:2, c(b = 3L), .name_spec = zap_outer_spec))
      #> [1] ""  ""  "b"

- Fixed several performance issues in
  [`vec_c()`](https://vctrs.r-lib.org/dev/reference/vec_c.md) and
  [`vec_unchop()`](https://vctrs.r-lib.org/dev/reference/vec_unchop.md)
  with named vectors.

- The restriction that S3 lists must have a list-based proxy to be
  considered lists by
  [`vec_is_list()`](https://vctrs.r-lib.org/dev/reference/vec_is_list.md)
  has been removed
  ([\#1208](https://github.com/r-lib/vctrs/issues/1208)).

- New performant
  [`data_frame()`](https://vctrs.r-lib.org/dev/reference/data_frame.md)
  constructor for creating data frames in a way that follows tidyverse
  semantics. Among other things, inputs are recycled using tidyverse
  recycling rules, strings are never converted to factors, list-columns
  are easier to create, and unnamed data frame input is automatically
  spliced.

- New [`df_list()`](https://vctrs.r-lib.org/dev/reference/df_list.md)
  for safely and consistently constructing the data structure underlying
  a data frame, a named list of equal-length vectors. It is useful in
  combination with
  [`new_data_frame()`](https://vctrs.r-lib.org/dev/reference/new_data_frame.md)
  for creating user-friendly constructors for data frame subclasses that
  use the tidyverse rules for recycling and determining types.

- Fixed performance issue with
  [`vec_order()`](https://vctrs.r-lib.org/dev/reference/vec_order.md) on
  classed vectors which affected
  [`dplyr::group_by()`](https://dplyr.tidyverse.org/reference/group_by.html)
  (tidyverse/dplyr#5423).

- [`vec_set_names()`](https://vctrs.r-lib.org/dev/reference/vec_names.md)
  no longer alters the input in-place
  ([\#1194](https://github.com/r-lib/vctrs/issues/1194)).

- New
  [`vec_proxy_order()`](https://vctrs.r-lib.org/dev/reference/vec_proxy_compare.md)
  that provides an ordering proxy for use in
  [`vec_order()`](https://vctrs.r-lib.org/dev/reference/vec_order.md)
  and
  [`vec_sort()`](https://vctrs.r-lib.org/dev/reference/vec_order.md).
  The default method falls through to
  [`vec_proxy_compare()`](https://vctrs.r-lib.org/dev/reference/vec_proxy_compare.md).
  Lists are special cased, and return an integer vector proxy that
  orders by first appearance.

- List columns in data frames are no longer comparable through
  [`vec_compare()`](https://vctrs.r-lib.org/dev/reference/vec_compare.md).

- The experimental `relax` argument has been removed from
  [`vec_proxy_compare()`](https://vctrs.r-lib.org/dev/reference/vec_proxy_compare.md).

## vctrs 0.3.2

CRAN release: 2020-07-15

- Fixed a performance issue in `bind_rows()` with S3 columns
  ([\#1122](https://github.com/r-lib/vctrs/issues/1122),
  [\#1124](https://github.com/r-lib/vctrs/issues/1124),
  [\#1151](https://github.com/r-lib/vctrs/issues/1151),
  tidyverse/dplyr#5327).

- [`vec_slice()`](https://vctrs.r-lib.org/dev/reference/vec_slice.md)
  now checks sizes of data frame columns in case the data structure is
  corrupt ([\#552](https://github.com/r-lib/vctrs/issues/552)).

- The native routines in vctrs now dispatch and evaluate in the vctrs
  namespace. This improves the continuity of evaluation in backtraces.

- [`new_data_frame()`](https://vctrs.r-lib.org/dev/reference/new_data_frame.md)
  is now twice as fast when `class` is supplied.

- New
  [`vec_names2()`](https://vctrs.r-lib.org/dev/reference/vec_names.md),
  [`vec_names()`](https://vctrs.r-lib.org/dev/reference/vec_names.md)
  and
  [`vec_set_names()`](https://vctrs.r-lib.org/dev/reference/vec_names.md)
  ([\#1173](https://github.com/r-lib/vctrs/issues/1173)).

## vctrs 0.3.1

CRAN release: 2020-06-05

- [`vec_slice()`](https://vctrs.r-lib.org/dev/reference/vec_slice.md) no
  longer restores attributes of foreign objects for which a `[` method
  exist. This fixes an issue with `ts` objects which were previously
  incorrectly restored.

- The [`as.list()`](https://rdrr.io/r/base/list.html) method for
  `vctrs_rcrd` objects has been removed in favor of directly using the
  method for `vctrs_vctr`, which calls
  [`vec_chop()`](https://vctrs.r-lib.org/dev/reference/vec_chop.md).

- [`vec_c()`](https://vctrs.r-lib.org/dev/reference/vec_c.md) and
  [`vec_rbind()`](https://vctrs.r-lib.org/dev/reference/vec_bind.md) now
  fall back to [`base::c()`](https://rdrr.io/r/base/c.html) if the
  inputs have a common class hierarchy for which a
  [`c()`](https://rdrr.io/r/base/c.html) method is implemented but no
  self-to-self
  [`vec_ptype2()`](https://vctrs.r-lib.org/dev/reference/vec_ptype2.md)
  method is implemented.

- [`vec_rbind()`](https://vctrs.r-lib.org/dev/reference/vec_bind.md) now
  internally calls
  [`vec_proxy()`](https://vctrs.r-lib.org/dev/reference/vec_proxy.md)
  and
  [`vec_restore()`](https://vctrs.r-lib.org/dev/reference/vec_proxy.md)
  on the data frame common type that is used to create the output
  ([\#1109](https://github.com/r-lib/vctrs/issues/1109)).

- `vec_as_location2("0")` now works correctly
  ([\#1131](https://github.com/r-lib/vctrs/issues/1131)).

- `?reference-faq-compatibility` is a new reference guide on vctrs
  primitives. It includes an overview of the fallbacks to base R
  generics implemented in vctrs for compatibility with existing classes.

- The documentation of vctrs functions now includes a Dependencies
  section to reference which other vctrs operations are called from that
  function. By following the dependencies links recursively, you will
  find the vctrs primitives on which an operation relies.

### CRAN results

- Fixed type declaration mismatches revealed by LTO build.
- Fixed r-devel issue with new
  [`c.factor()`](https://rdrr.io/r/base/factor.html) method.

## vctrs 0.3.0

CRAN release: 2020-05-11

This version features an overhaul of the coercion system to make it more
consistent and easier to implement. See the *Breaking changes* and *Type
system* sections for details.

There are three new documentation topics if you’d like to learn how to
implement coercion methods to make your class compatible with tidyverse
packages like dplyr:

- <https://vctrs.r-lib.org/reference/theory-faq-coercion.html> for an
  overview of the coercion mechanism in vctrs.

- <https://vctrs.r-lib.org/reference/howto-faq-coercion.html> for a
  practical guide about implementing methods for vectors.

- <https://vctrs.r-lib.org/reference/howto-faq-coercion-data-frame.html>
  for a practical guide about implementing methods for data frames.

### Reverse dependencies troubleshooting

The following errors are caused by breaking changes.

- `"Can't convert <character> to <list>."`

  [`vec_cast()`](https://vctrs.r-lib.org/dev/reference/vec_cast.md) no
  longer converts to list. Use
  [`vec_chop()`](https://vctrs.r-lib.org/dev/reference/vec_chop.md) or
  [`as.list()`](https://rdrr.io/r/base/list.html) instead.

- `"Can't convert <integer> to <character>."`

  [`vec_cast()`](https://vctrs.r-lib.org/dev/reference/vec_cast.md) no
  longer converts to character. Use
  [`as.character()`](https://rdrr.io/r/base/character.html)to deparse
  objects.

- `"names for target but not for current"`

  Names of list-columns are now preserved by
  [`vec_rbind()`](https://vctrs.r-lib.org/dev/reference/vec_bind.md).
  Adjust tests accordingly.

### Breaking changes

- Double-dispatch methods for
  [`vec_ptype2()`](https://vctrs.r-lib.org/dev/reference/vec_ptype2.md)
  and [`vec_cast()`](https://vctrs.r-lib.org/dev/reference/vec_cast.md)
  are no longer inherited
  ([\#710](https://github.com/r-lib/vctrs/issues/710)). Class
  implementers must implement one set of methods for each compatible
  class.

  For example, a tibble subclass no longer inherits from the
  [`vec_ptype2()`](https://vctrs.r-lib.org/dev/reference/vec_ptype2.md)
  methods between `tbl_df` and `data.frame`. This means that you
  explicitly need to implement
  [`vec_ptype2()`](https://vctrs.r-lib.org/dev/reference/vec_ptype2.md)
  methods with `tbl_df` and `data.frame`.

  This change requires a bit more work from class maintainers but is
  safer because the coercion hierarchies are generally different from
  class hierarchies. See the S3 dispatch section of
  [`?vec_ptype2`](https://vctrs.r-lib.org/dev/reference/vec_ptype2.md)
  for more information.

- [`vec_cast()`](https://vctrs.r-lib.org/dev/reference/vec_cast.md) is
  now restricted to the same conversions as
  [`vec_ptype2()`](https://vctrs.r-lib.org/dev/reference/vec_ptype2.md)
  methods ([\#606](https://github.com/r-lib/vctrs/issues/606),
  [\#741](https://github.com/r-lib/vctrs/issues/741)). This change is
  motivated by safety and performance:

  - It is generally sloppy to generically convert arbitrary inputs to
    one type. Restricted coercions are more predictable and allow your
    code to fail earlier when there is a type issue.

  - When unrestricted conversions are useful, this is generally towards
    a known type. For example,
    [`glue::glue()`](https://glue.tidyverse.org/reference/glue.html)
    needs to convert arbitrary inputs to the known character type. In
    this case, using double dispatch instead of a single dispatch
    generic like
    [`as.character()`](https://rdrr.io/r/base/character.html) is
    wasteful.

  - To implement the useful semantics of coercible casts (already used
    in
    [`vec_assign()`](https://vctrs.r-lib.org/dev/reference/vec_slice.md)),
    two double dispatch were needed. Now it can be done with one double
    dispatch by calling
    [`vec_cast()`](https://vctrs.r-lib.org/dev/reference/vec_cast.md)
    directly.

- [`stop_incompatible_cast()`](https://vctrs.r-lib.org/dev/reference/vctrs-conditions.md)
  now throws an error of class `vctrs_error_incompatible_type` rather
  than `vctrs_error_incompatible_cast`. This means that
  [`vec_cast()`](https://vctrs.r-lib.org/dev/reference/vec_cast.md) also
  throws errors of this class, which better aligns it with
  [`vec_ptype2()`](https://vctrs.r-lib.org/dev/reference/vec_ptype2.md)
  now that they are restricted to the same conversions.

- The `y` argument of
  [`stop_incompatible_cast()`](https://vctrs.r-lib.org/dev/reference/vctrs-conditions.md)
  has been renamed to `to` to better match `to_arg`.

### Type system

- Double-dispatch methods for
  [`vec_ptype2()`](https://vctrs.r-lib.org/dev/reference/vec_ptype2.md)
  and [`vec_cast()`](https://vctrs.r-lib.org/dev/reference/vec_cast.md)
  are now easier to implement. They no longer need any the boiler plate.
  Implementing a method for classes `foo` and `bar` is now as simple as:

      #' @export
      vec_ptype2.foo.bar <- function(x, y, ...) new_foo()

  vctrs also takes care of implementing the default and unspecified
  methods. If you have implemented these methods, they are no longer
  called and can now be removed.

  One consequence of the new dispatch mechanism is that
  [`NextMethod()`](https://rdrr.io/r/base/UseMethod.html) is now
  completely unsupported. This is for the best as it never worked
  correctly in a double-dispatch setting. Parent methods must now be
  called manually.

- [`vec_ptype2()`](https://vctrs.r-lib.org/dev/reference/vec_ptype2.md)
  methods now get zero-size prototypes as inputs. This guarantees that
  methods do not peek at the data to determine the richer type.

- [`vec_is_list()`](https://vctrs.r-lib.org/dev/reference/vec_is_list.md)
  no longer allows S3 lists that implement a
  [`vec_proxy()`](https://vctrs.r-lib.org/dev/reference/vec_proxy.md)
  method to automatically be considered lists. A S3 list must explicitly
  inherit from `"list"` in the base class to be considered a list.

- [`vec_restore()`](https://vctrs.r-lib.org/dev/reference/vec_proxy.md)
  no longer restores row names if the target is not a data frame. This
  fixes an issue where `POSIXlt` objects would carry a `row.names`
  attribute after a proxy/restore roundtrip.

- [`vec_cast()`](https://vctrs.r-lib.org/dev/reference/vec_cast.md) to
  and from data frames preserves the row names of inputs.

- The internal function
  [`vec_names()`](https://vctrs.r-lib.org/dev/reference/vec_names.md)
  now returns row names if the input is a data frame. Similarly,
  [`vec_set_names()`](https://vctrs.r-lib.org/dev/reference/vec_names.md)
  sets row names on data frames. This is part of a general effort at
  making row names the vector names of data frames in vctrs.

  If necessary, the row names are repaired verbosely but without error
  to make them unique. This should be a mostly harmless change for
  users, but it could break unit tests in packages if they make
  assumptions about the row names.

### Compatibility and fallbacks

- With the double dispatch changes, the coercion methods are no longer
  inherited from parent classes. This is because the coercion hierarchy
  is in principle different from the S3 hierarchy. A consequence of this
  change is that subclasses that don’t implement coercion methods are
  now in principle incompatible.

  This is particularly problematic with subclasses of data frames for
  which throwing incompatible errors would be too incovenient for users.
  To work around this, we have implemented a fallback to the relevant
  base data frame class (either `data.frame` or `tbl_df`) in coercion
  methods ([\#981](https://github.com/r-lib/vctrs/issues/981)). This
  fallback is silent unless you set the `vctrs:::warn_on_fallback`
  option to `TRUE`.

  In the future we may extend this fallback principle to other base
  types when they are explicitly included in the class vector (such as
  `"list"`).

- Improved support for foreign classes in the combining operations
  [`vec_c()`](https://vctrs.r-lib.org/dev/reference/vec_c.md),
  [`vec_rbind()`](https://vctrs.r-lib.org/dev/reference/vec_bind.md),
  and
  [`vec_unchop()`](https://vctrs.r-lib.org/dev/reference/vec_unchop.md).
  A foreign class is a class that doesn’t implement
  [`vec_ptype2()`](https://vctrs.r-lib.org/dev/reference/vec_ptype2.md).
  When all the objects to combine have the same foreign class, one of
  these fallbacks is invoked:

  - If the class implements a
    [`base::c()`](https://rdrr.io/r/base/c.html) method, the method is
    used for the combination. (FIXME:
    [`vec_rbind()`](https://vctrs.r-lib.org/dev/reference/vec_bind.md)
    currently doesn’t use this fallback.)

  - Otherwise if the objects have identical attributes and the same base
    type, we consider them to be compatible. The vectors are
    concatenated and the attributes are restored
    ([\#776](https://github.com/r-lib/vctrs/issues/776)).

  These fallbacks do not make your class completely compatible with
  vctrs-powered packages, but they should help in many simple cases.

- [`vec_c()`](https://vctrs.r-lib.org/dev/reference/vec_c.md) and
  [`vec_unchop()`](https://vctrs.r-lib.org/dev/reference/vec_unchop.md)
  now fall back to [`base::c()`](https://rdrr.io/r/base/c.html) for S4
  objects if the object doesn’t implement
  [`vec_ptype2()`](https://vctrs.r-lib.org/dev/reference/vec_ptype2.md)
  but sets an S4 [`c()`](https://rdrr.io/r/base/c.html) method
  ([\#919](https://github.com/r-lib/vctrs/issues/919)).

### Vector operations

- [`vec_rbind()`](https://vctrs.r-lib.org/dev/reference/vec_bind.md) and
  [`vec_c()`](https://vctrs.r-lib.org/dev/reference/vec_c.md) with data
  frame inputs now consistently preserve the names of list-columns,
  df-columns, and matrix-columns
  ([\#689](https://github.com/r-lib/vctrs/issues/689)). This can cause
  some false positives in unit tests, if they are sensitive to internal
  names ([\#1007](https://github.com/r-lib/vctrs/issues/1007)).

- [`vec_rbind()`](https://vctrs.r-lib.org/dev/reference/vec_bind.md) now
  repairs row names silently to avoid confusing messages when the row
  names are not informative and were not created on purpose.

- [`vec_rbind()`](https://vctrs.r-lib.org/dev/reference/vec_bind.md)
  gains option to treat input names as row names. This is disabled by
  default ([\#966](https://github.com/r-lib/vctrs/issues/966)).

- New [`vec_rep()`](https://vctrs.r-lib.org/dev/reference/vec-rep.md)
  and
  [`vec_rep_each()`](https://vctrs.r-lib.org/dev/reference/vec-rep.md)
  for repeating an entire vector and elements of a vector, respectively.
  These two functions provide a clearer interface for the functionality
  of
  [`vec_repeat()`](https://vctrs.r-lib.org/dev/reference/vec_repeat.md),
  which is now deprecated.

- [`vec_cbind()`](https://vctrs.r-lib.org/dev/reference/vec_bind.md) now
  calls
  [`vec_restore()`](https://vctrs.r-lib.org/dev/reference/vec_proxy.md)
  on inputs emptied of their columns before computing the common type.
  This has consequences for data frame classes with special columns that
  devolve into simpler classes when the columns are subsetted out. These
  classes are now always simplified by
  [`vec_cbind()`](https://vctrs.r-lib.org/dev/reference/vec_bind.md).

  For instance, column-binding a grouped data frame with a data frame
  now produces a tibble (the simplified class of a grouped data frame).

- [`vec_match()`](https://vctrs.r-lib.org/dev/reference/vec_match.md)
  and [`vec_in()`](https://vctrs.r-lib.org/dev/reference/vec_match.md)
  gain parameters for argument tags
  ([\#944](https://github.com/r-lib/vctrs/issues/944)).

- The internal version of
  [`vec_assign()`](https://vctrs.r-lib.org/dev/reference/vec_slice.md)
  now has support for assigning names and inner names. For data frames,
  the names are assigned recursively.

- [`vec_assign()`](https://vctrs.r-lib.org/dev/reference/vec_slice.md)
  gains `x_arg` and `value_arg` parameters
  ([\#918](https://github.com/r-lib/vctrs/issues/918)).

- [`vec_group_loc()`](https://vctrs.r-lib.org/dev/reference/vec_group.md),
  which powers
  [`dplyr::group_by()`](https://dplyr.tidyverse.org/reference/group_by.html),
  now has more efficient vector access
  ([\#911](https://github.com/r-lib/vctrs/issues/911)).

- [`vec_ptype()`](https://vctrs.r-lib.org/dev/reference/vec_ptype.md)
  gained an `x_arg` argument.

- New
  [`list_sizes()`](https://vctrs.r-lib.org/dev/reference/vec_size.md)
  for computing the size of every element in a list.
  [`list_sizes()`](https://vctrs.r-lib.org/dev/reference/vec_size.md) is
  to [`vec_size()`](https://vctrs.r-lib.org/dev/reference/vec_size.md)
  as [`lengths()`](https://rdrr.io/r/base/lengths.html) is to
  [`length()`](https://rdrr.io/r/base/length.html), except that it only
  supports lists. Atomic vectors and data frames result in an error.

- [`new_data_frame()`](https://vctrs.r-lib.org/dev/reference/new_data_frame.md)
  infers size from row names when `n = NULL`
  ([\#894](https://github.com/r-lib/vctrs/issues/894)).

- [`vec_c()`](https://vctrs.r-lib.org/dev/reference/vec_c.md) now
  accepts [`rlang::zap()`](https://rlang.r-lib.org/reference/zap.html)
  as `.name_spec` input. The returned vector is then always unnamed, and
  the names do not cause errors when they can’t be combined. They are
  still used to create more informative messages when the inputs have
  incompatible types
  ([\#232](https://github.com/r-lib/vctrs/issues/232)).

### Classes

- vctrs now supports the `data.table` class. The common type of a data
  frame and a data table is a data table.

- [`new_vctr()`](https://vctrs.r-lib.org/dev/reference/new_vctr.md) now
  always appends a base `"list"` class to list `.data` to be compatible
  with changes to
  [`vec_is_list()`](https://vctrs.r-lib.org/dev/reference/vec_is_list.md).
  This affects
  [`new_list_of()`](https://vctrs.r-lib.org/dev/reference/new_list_of.md),
  which now returns an object with a base class of `"list"`.

- dplyr methods are now implemented for
  [`vec_restore()`](https://vctrs.r-lib.org/dev/reference/vec_proxy.md),
  [`vec_ptype2()`](https://vctrs.r-lib.org/dev/reference/vec_ptype2.md),
  and [`vec_cast()`](https://vctrs.r-lib.org/dev/reference/vec_cast.md).
  The user-visible consequence (and breaking change) is that row-binding
  a grouped data frame and a data frame or tibble now returns a grouped
  data frame. It would previously return a tibble.

- The `is.na<-()` method for `vctrs_vctr` now supports numeric and
  character subscripts to indicate where to insert missing values
  ([\#947](https://github.com/r-lib/vctrs/issues/947)).

- Improved support for vector-like S4 objects
  ([\#550](https://github.com/r-lib/vctrs/issues/550),
  [\#551](https://github.com/r-lib/vctrs/issues/551)).

- The base classes `AsIs` and `table` have vctrs methods
  ([\#904](https://github.com/r-lib/vctrs/issues/904),
  [\#906](https://github.com/r-lib/vctrs/issues/906)).

- `POSIXlt` and `POSIXct` vectors are handled more consistently
  ([\#901](https://github.com/r-lib/vctrs/issues/901)).

- Ordered factors that do not have identical levels are now
  incompatible. They are now incompatible with all factors.

### Indexing and names

- [`vec_as_subscript()`](https://vctrs.r-lib.org/dev/reference/vec_as_subscript.md)
  now fails when the subscript is a matrix or an array, consistently
  with
  [`vec_as_location()`](https://vctrs.r-lib.org/dev/reference/vec_as_location.md).

- Improved error messages in
  [`vec_as_location()`](https://vctrs.r-lib.org/dev/reference/vec_as_location.md)
  when subscript is a matrix or array
  ([\#936](https://github.com/r-lib/vctrs/issues/936)).

- [`vec_as_location2()`](https://vctrs.r-lib.org/dev/reference/vec_as_location.md)
  properly picks up `subscript_arg` (tidyverse/tibble#735).

- [`vec_as_names()`](https://vctrs.r-lib.org/dev/reference/vec_as_names.md)
  now has more informative error messages when names are not unique
  ([\#882](https://github.com/r-lib/vctrs/issues/882)).

- [`vec_as_names()`](https://vctrs.r-lib.org/dev/reference/vec_as_names.md)
  gains a `repair_arg` argument that when set will cause
  `repair = "check_unique"` to generate an informative hint
  ([\#692](https://github.com/r-lib/vctrs/issues/692)).

### Conditions

- [`stop_incompatible_type()`](https://vctrs.r-lib.org/dev/reference/vctrs-conditions.md)
  now has an `action` argument for customizing whether the coercion
  error came from
  [`vec_ptype2()`](https://vctrs.r-lib.org/dev/reference/vec_ptype2.md)
  or [`vec_cast()`](https://vctrs.r-lib.org/dev/reference/vec_cast.md).
  [`stop_incompatible_cast()`](https://vctrs.r-lib.org/dev/reference/vctrs-conditions.md)
  is now a thin wrapper around
  `stop_incompatible_type(action = "convert")`.

- `stop_` functions now take `details` after the dots. This argument can
  no longer be passed by position.

- Supplying both `details` and `message` to the `stop_` functions is now
  an internal error.

- `x_arg`, `y_arg`, and `to_arg` are now compulsory arguments in `stop_`
  functions like
  [`stop_incompatible_type()`](https://vctrs.r-lib.org/dev/reference/vctrs-conditions.md).

- Lossy cast errors are now considered internal. Please don’t test for
  the class or explicitly handle them.

- New argument `loss_type` for the experimental function
  [`maybe_lossy_cast()`](https://vctrs.r-lib.org/dev/reference/maybe_lossy_cast.md).
  It can take the values “precision” or “generality” to indicate in the
  error message which kind of loss is the error about (double to integer
  loses precision, character to factor loses generality).

- Coercion and recycling errors are now more consistent.

### CRAN results

- Fixed clang-UBSAN error “nan is outside the range of representable
  values of type ‘int’”
  ([\#902](https://github.com/r-lib/vctrs/issues/902)).

- Fixed compilation of stability vignette following the date conversion
  changes on R-devel.

## vctrs 0.2.4

CRAN release: 2020-03-10

- Factors and dates methods are now implemented in C for efficiency.

- [`new_data_frame()`](https://vctrs.r-lib.org/dev/reference/new_data_frame.md)
  now correctly updates attributes and supports merging of the `"names"`
  and `"row.names"` arguments
  ([\#883](https://github.com/r-lib/vctrs/issues/883)).

- [`vec_match()`](https://vctrs.r-lib.org/dev/reference/vec_match.md)
  gains an `na_equal` argument
  ([\#718](https://github.com/r-lib/vctrs/issues/718)).

- [`vec_chop()`](https://vctrs.r-lib.org/dev/reference/vec_chop.md)’s
  `indices` argument has been restricted to positive integer vectors.
  Character and logical subscripts haven’t proven useful, and this
  aligns
  [`vec_chop()`](https://vctrs.r-lib.org/dev/reference/vec_chop.md) with
  [`vec_unchop()`](https://vctrs.r-lib.org/dev/reference/vec_unchop.md),
  for which only positive integer vectors make sense.

- New
  [`vec_unchop()`](https://vctrs.r-lib.org/dev/reference/vec_unchop.md)
  for combining a list of vectors into a single vector. It is similar to
  [`vec_c()`](https://vctrs.r-lib.org/dev/reference/vec_c.md), but gives
  greater control over how the elements are placed in the output through
  the use of a secondary `indices` argument.

- Breaking change: When `.id` is supplied,
  [`vec_rbind()`](https://vctrs.r-lib.org/dev/reference/vec_bind.md) now
  creates the identifier column at the start of the data frame rather
  than at the end.

- `numeric_version` and `package_version` lists are now treated as
  vectors ([\#723](https://github.com/r-lib/vctrs/issues/723)).

- [`vec_slice()`](https://vctrs.r-lib.org/dev/reference/vec_slice.md)
  now properly handles symbols and S3 subscripts.

- [`vec_as_location()`](https://vctrs.r-lib.org/dev/reference/vec_as_location.md)
  and
  [`vec_as_subscript()`](https://vctrs.r-lib.org/dev/reference/vec_as_subscript.md)
  are now fully implemented in C for efficiency.

- [`num_as_location()`](https://vctrs.r-lib.org/dev/reference/vec_as_location.md)
  gains a new argument, `zero`, for controlling whether to `"remove"`,
  `"ignore"`, or `"error"` on zero values
  ([\#852](https://github.com/r-lib/vctrs/issues/852)).

## vctrs 0.2.3

CRAN release: 2020-02-20

- The main feature of this release is considerable performance
  improvements with factors and dates.

- [`vec_c()`](https://vctrs.r-lib.org/dev/reference/vec_c.md) now falls
  back to [`base::c()`](https://rdrr.io/r/base/c.html) if the vector
  doesn’t implement
  [`vec_ptype2()`](https://vctrs.r-lib.org/dev/reference/vec_ptype2.md)
  but implements [`c()`](https://rdrr.io/r/base/c.html). This should
  improve the compatibility of vctrs-based functions with foreign
  classes ([\#801](https://github.com/r-lib/vctrs/issues/801)).

- [`new_data_frame()`](https://vctrs.r-lib.org/dev/reference/new_data_frame.md)
  is now faster.

- New
  [`vec_is_list()`](https://vctrs.r-lib.org/dev/reference/vec_is_list.md)
  for detecting if a vector is a list in the vctrs sense. For instance,
  objects of class `lm` are not lists. In general, classes need to
  explicitly inherit from `"list"` to be considered as lists by vctrs.

- Unspecified vectors of `NA` can now be assigned into a list
  ([\#819](https://github.com/r-lib/vctrs/issues/819)).

      x <- list(1, 2)
      vec_slice(x, 1) <- NA
      x
      #> [[1]]
      #> NULL
      #>
      #> [[2]]
      #> 2

- [`vec_ptype()`](https://vctrs.r-lib.org/dev/reference/vec_ptype.md)
  now errors on scalar inputs
  ([\#807](https://github.com/r-lib/vctrs/issues/807)).

- [`vec_ptype_finalise()`](https://vctrs.r-lib.org/dev/reference/vctrs-unspecified.md)
  is now recursive over all data frame types, ensuring that unspecified
  columns are correctly finalised to logical
  ([\#800](https://github.com/r-lib/vctrs/issues/800)).

- [`vec_ptype()`](https://vctrs.r-lib.org/dev/reference/vec_ptype.md)
  now correctly handles unspecified columns in data frames, and will
  always return an unspecified column type
  ([\#800](https://github.com/r-lib/vctrs/issues/800)).

- [`vec_slice()`](https://vctrs.r-lib.org/dev/reference/vec_slice.md)
  and [`vec_chop()`](https://vctrs.r-lib.org/dev/reference/vec_chop.md)
  now work correctly with
  [`bit64::integer64()`](https://bit64.r-lib.org/reference/bit64-package.html)
  objects when an `NA` subscript is supplied. By extension, this means
  that [`vec_init()`](https://vctrs.r-lib.org/dev/reference/vec_init.md)
  now works with these objects as well
  ([\#813](https://github.com/r-lib/vctrs/issues/813)).

- [`vec_rbind()`](https://vctrs.r-lib.org/dev/reference/vec_bind.md) now
  binds row names. When named inputs are supplied and `names_to` is
  `NULL`, the names define row names. If `names_to` is supplied, they
  are assigned in the column name as before.

- [`vec_cbind()`](https://vctrs.r-lib.org/dev/reference/vec_bind.md) now
  uses the row names of the first named input.

- The [`c()`](https://rdrr.io/r/base/c.html) method for `vctrs_vctr` now
  throws an error when `recursive` or `use.names` is supplied
  ([\#791](https://github.com/r-lib/vctrs/issues/791)).

## vctrs 0.2.2

CRAN release: 2020-01-24

- New
  [`vec_as_subscript()`](https://vctrs.r-lib.org/dev/reference/vec_as_subscript.md)
  function to cast inputs to the base type of a subscript (logical,
  numeric, or character).
  [`vec_as_index()`](https://vctrs.r-lib.org/dev/reference/vec_as_index.md)
  has been renamed to
  [`vec_as_location()`](https://vctrs.r-lib.org/dev/reference/vec_as_location.md).
  Use
  [`num_as_location()`](https://vctrs.r-lib.org/dev/reference/vec_as_location.md)
  if you need more options to control how numeric subscripts are
  converted to a vector of locations.

- New
  [`vec_as_subscript2()`](https://vctrs.r-lib.org/dev/reference/vec_as_subscript.md),
  [`vec_as_location2()`](https://vctrs.r-lib.org/dev/reference/vec_as_location.md),
  and
  [`num_as_location2()`](https://vctrs.r-lib.org/dev/reference/vec_as_location.md)
  variants for validating scalar subscripts and locations (e.g. for
  indexing with `[[`).

- [`vec_as_location()`](https://vctrs.r-lib.org/dev/reference/vec_as_location.md)
  now preserves names of its inputs if possible.

- [`vec_ptype2()`](https://vctrs.r-lib.org/dev/reference/vec_ptype2.md)
  methods for base classes now prevent inheritance. This makes sense
  because the subtyping graph created by
  [`vec_ptype2()`](https://vctrs.r-lib.org/dev/reference/vec_ptype2.md)
  methods is generally not the same as the inheritance relationships
  defined by S3 classes. For instance, subclasses are often a richer
  type than their superclasses, and should often be declared as
  supertypes
  (e.g. [`vec_ptype2()`](https://vctrs.r-lib.org/dev/reference/vec_ptype2.md)
  should return the subclass).

  We introduced this breaking change in a patch release because
  [`new_vctr()`](https://vctrs.r-lib.org/dev/reference/new_vctr.md) now
  adds the base type to the class vector by default, which caused
  [`vec_ptype2()`](https://vctrs.r-lib.org/dev/reference/vec_ptype2.md)
  to dispatch erroneously to the methods for base types. We’ll finish
  switching to this approach in vctrs 0.3.0 for the rest of the base S3
  classes (dates, data frames, …).

- [`vec_equal_na()`](https://vctrs.r-lib.org/dev/reference/vec_equal_na.md)
  now works with complex vectors.

- `vctrs_vctr` class gains an
  [`as.POSIXlt()`](https://rdrr.io/r/base/as.POSIXlt.html) method
  ([\#717](https://github.com/r-lib/vctrs/issues/717)).

- [`vec_is()`](https://vctrs.r-lib.org/dev/reference/vec_assert.md) now
  ignores names and row names
  ([\#707](https://github.com/r-lib/vctrs/issues/707)).

- [`vec_slice()`](https://vctrs.r-lib.org/dev/reference/vec_slice.md)
  now support Altvec vectors
  ([@jimhester](https://github.com/jimhester),
  [\#696](https://github.com/r-lib/vctrs/issues/696)).

- [`vec_proxy_equal()`](https://vctrs.r-lib.org/dev/reference/vec_proxy_equal.md)
  is now applied recursively across the columns of data frames
  ([\#641](https://github.com/r-lib/vctrs/issues/641)).

- [`vec_split()`](https://vctrs.r-lib.org/dev/reference/vec_split.md) no
  longer returns the `val` column as a `list_of`. It is now returned as
  a bare list ([\#660](https://github.com/r-lib/vctrs/issues/660)).

- Complex numbers are now coercible with integer and double
  ([\#564](https://github.com/r-lib/vctrs/issues/564)).

- zeallot has been moved from Imports to Suggests, meaning that `%<-%`
  is no longer re-exported from vctrs.

- [`vec_equal()`](https://vctrs.r-lib.org/dev/reference/vec_equal.md) no
  longer propagates missing values when comparing list elements. This
  means that `vec_equal(list(NULL), list(NULL))` will continue to return
  `NA` because `NULL` is the missing element for a list, but now
  `vec_equal(list(NA), list(NA))` returns `TRUE` because the `NA` values
  are compared directly without checking for missingness.

- Lists of expressions are now supported in
  [`vec_equal()`](https://vctrs.r-lib.org/dev/reference/vec_equal.md)
  and functions that compare elements, such as
  [`vec_unique()`](https://vctrs.r-lib.org/dev/reference/vec_unique.md)
  and
  [`vec_match()`](https://vctrs.r-lib.org/dev/reference/vec_match.md).
  This ensures that they work with the result of modeling functions like
  [`glm()`](https://rdrr.io/r/stats/glm.html) and
  [`mgcv::gam()`](https://rdrr.io/pkg/mgcv/man/gam.html) which store
  “family” objects containing expressions
  ([\#643](https://github.com/r-lib/vctrs/issues/643)).

- [`new_vctr()`](https://vctrs.r-lib.org/dev/reference/new_vctr.md)
  gains an experimental `inherit_base_type` argument which determines
  whether or not the class of the underlying type will be included in
  the class.

- [`list_of()`](https://vctrs.r-lib.org/dev/reference/list_of.md) now
  inherits explicitly from “list”
  ([\#593](https://github.com/r-lib/vctrs/issues/593)).

- [`vec_ptype()`](https://vctrs.r-lib.org/dev/reference/vec_ptype.md)
  has relaxed default behaviour for base types; now if two vectors both
  inherit from (e.g.) “character”, the common type is also “character”
  ([\#497](https://github.com/r-lib/vctrs/issues/497)).

- [`vec_equal()`](https://vctrs.r-lib.org/dev/reference/vec_equal.md)
  now correctly treats `NULL` as the missing value element for lists
  ([\#653](https://github.com/r-lib/vctrs/issues/653)).

- [`vec_cast()`](https://vctrs.r-lib.org/dev/reference/vec_cast.md) now
  casts data frames to lists rowwise, i.e. to a list of data frames of
  size 1. This preserves the invariant of
  `vec_size(vec_cast(x, to)) == vec_size(x)`
  ([\#639](https://github.com/r-lib/vctrs/issues/639)).

- Positive and negative 0 are now considered equivalent by all functions
  that check for equality or uniqueness
  ([\#637](https://github.com/r-lib/vctrs/issues/637)).

- New experimental functions
  [`vec_group_rle()`](https://vctrs.r-lib.org/dev/reference/vec_group.md)
  for returning run length encoded groups;
  [`vec_group_id()`](https://vctrs.r-lib.org/dev/reference/vec_group.md)
  for constructing group identifiers from a vector;
  [`vec_group_loc()`](https://vctrs.r-lib.org/dev/reference/vec_group.md)
  for computing the locations of unique groups in a vector
  ([\#514](https://github.com/r-lib/vctrs/issues/514)).

- New [`vec_chop()`](https://vctrs.r-lib.org/dev/reference/vec_chop.md)
  for repeatedly slicing a vector. It efficiently captures the pattern
  of `map(indices, vec_slice, x = x)`.

- Support for multiple character encodings has been added to functions
  that compare elements within a single vector, such as
  [`vec_unique()`](https://vctrs.r-lib.org/dev/reference/vec_unique.md),
  and across multiple vectors, such as
  [`vec_match()`](https://vctrs.r-lib.org/dev/reference/vec_match.md).
  When multiple encodings are encountered, a translation to UTF-8 is
  performed before any comparisons are made
  ([\#600](https://github.com/r-lib/vctrs/issues/600),
  [\#553](https://github.com/r-lib/vctrs/issues/553)).

- Equality and ordering methods are now implemented for raw and complex
  vectors ([@romainfrancois](https://github.com/romainfrancois)).

## vctrs 0.2.1

CRAN release: 2019-12-17

Maintenance release for CRAN checks.

## vctrs 0.2.0

CRAN release: 2019-07-05

With the 0.2.0 release, many vctrs functions have been rewritten with
native C code to improve performance. Functions like
[`vec_c()`](https://vctrs.r-lib.org/dev/reference/vec_c.md) and
[`vec_rbind()`](https://vctrs.r-lib.org/dev/reference/vec_bind.md)
should now be fast enough to be used in packages. This is an ongoing
effort, for instance the handling of factors and dates has not been
rewritten yet. These classes still slow down vctrs primitives.

The API in 0.2.0 has been updated, please see a list of breaking changes
below. vctrs has now graduated from experimental to a maturing package.
Please note that API changes are still planned for future releases, for
instance
[`vec_ptype2()`](https://vctrs.r-lib.org/dev/reference/vec_ptype2.md)
and [`vec_cast()`](https://vctrs.r-lib.org/dev/reference/vec_cast.md)
might need to return a sentinel instead of failing with an error when
there is no common type or possible cast.

### Breaking changes

- Lossy casts now throw errors of type `vctrs_error_cast_lossy`.
  Previously these were warnings. You can suppress these errors
  selectively with
  [`allow_lossy_cast()`](https://vctrs.r-lib.org/dev/reference/vctrs-conditions.md)
  to get the partial cast results. To implement your own lossy cast
  operation, call the new exported function
  [`maybe_lossy_cast()`](https://vctrs.r-lib.org/dev/reference/maybe_lossy_cast.md).

- [`vec_c()`](https://vctrs.r-lib.org/dev/reference/vec_c.md) now fails
  when an input is supplied with a name but has internal names or is
  length \> 1:

      vec_c(foo = c(a = 1))
      #> Error: Can't merge the outer name `foo` with a named vector.
      #> Please supply a `.name_spec` specification.

      vec_c(foo = 1:3)
      #> Error: Can't merge the outer name `foo` with a vector of length > 1.
      #> Please supply a `.name_spec` specification.

  You can supply a name specification that describes how to combine the
  external name of the input with its internal names or positions:

      # Name spec as glue string:
      vec_c(foo = c(a = 1), .name_spec = "{outer}_{inner}")

      # Name spec as a function:
      vec_c(foo = c(a = 1), .name_spec = function(outer, inner) paste(outer, inner, sep = "_"))
      vec_c(foo = c(a = 1), .name_spec = ~ paste(.x, .y, sep = "_"))

- [`vec_empty()`](https://vctrs.r-lib.org/dev/reference/vec_empty.md)
  has been renamed to
  [`vec_is_empty()`](https://vctrs.r-lib.org/dev/reference/vec_size.md).

- `vec_dim()` and `vec_dims()` are no longer exported.

- `vec_na()` has been renamed to
  [`vec_init()`](https://vctrs.r-lib.org/dev/reference/vec_init.md), as
  the primary use case is to initialize an output container.

- `vec_slice<-` is now type stable
  ([\#140](https://github.com/r-lib/vctrs/issues/140)). It always
  returns the same type as the LHS. If needed, the RHS is cast to the
  correct type, but only if both inputs are coercible. See examples in
  [`?vec_slice`](https://vctrs.r-lib.org/dev/reference/vec_slice.md).

- We have renamed the `type` particle to `ptype`:

  - [`vec_type()`](https://vctrs.r-lib.org/dev/reference/vec_type.md)
    =\>
    [`vec_ptype()`](https://vctrs.r-lib.org/dev/reference/vec_ptype.md)
  - [`vec_type2()`](https://vctrs.r-lib.org/dev/reference/vec_type.md)
    =\>
    [`vec_ptype2()`](https://vctrs.r-lib.org/dev/reference/vec_ptype2.md)
  - [`vec_type_common()`](https://vctrs.r-lib.org/dev/reference/vec_type.md)
    =\>
    [`vec_ptype_common()`](https://vctrs.r-lib.org/dev/reference/vec_ptype.md)

  Consequently,
  [`vec_ptype()`](https://vctrs.r-lib.org/dev/reference/vec_ptype.md)
  was renamed to
  [`vec_ptype_show()`](https://vctrs.r-lib.org/dev/reference/vec_ptype.md).

### New features

- New
  [`vec_proxy()`](https://vctrs.r-lib.org/dev/reference/vec_proxy.md)
  generic. This is the main customisation point in vctrs along with
  [`vec_restore()`](https://vctrs.r-lib.org/dev/reference/vec_proxy.md).
  You should only implement it when your type is designed around a
  non-vector class (atomic vectors, bare lists, data frames). In this
  case,
  [`vec_proxy()`](https://vctrs.r-lib.org/dev/reference/vec_proxy.md)
  should return such a vector class. The vctrs operations will be
  applied on the proxy and
  [`vec_restore()`](https://vctrs.r-lib.org/dev/reference/vec_proxy.md)
  is called to restore the original representation of your type.

  The most common case where you need to implement
  [`vec_proxy()`](https://vctrs.r-lib.org/dev/reference/vec_proxy.md) is
  for S3 lists. In vctrs, S3 lists are treated as scalars by default.
  This way we don’t treat objects like model fits as vectors. To prevent
  vctrs from treating your S3 list as a scalar, unclass it from the
  [`vec_proxy()`](https://vctrs.r-lib.org/dev/reference/vec_proxy.md)
  method. For instance here is the definition for `list_of`:

      #' @export
      vec_proxy.vctrs_list_of <- function(x) {
        unclass(x)
      }

  If you inherit from `vctrs_vctr` or `vctrs_rcrd` you don’t need to
  implement
  [`vec_proxy()`](https://vctrs.r-lib.org/dev/reference/vec_proxy.md).

- [`vec_c()`](https://vctrs.r-lib.org/dev/reference/vec_c.md),
  [`vec_rbind()`](https://vctrs.r-lib.org/dev/reference/vec_bind.md),
  and [`vec_cbind()`](https://vctrs.r-lib.org/dev/reference/vec_bind.md)
  gain a `.name_repair` argument
  ([\#227](https://github.com/r-lib/vctrs/issues/227),
  [\#229](https://github.com/r-lib/vctrs/issues/229)).

- [`vec_c()`](https://vctrs.r-lib.org/dev/reference/vec_c.md),
  [`vec_rbind()`](https://vctrs.r-lib.org/dev/reference/vec_bind.md),
  [`vec_cbind()`](https://vctrs.r-lib.org/dev/reference/vec_bind.md),
  and all functions relying on
  [`vec_ptype_common()`](https://vctrs.r-lib.org/dev/reference/vec_ptype.md)
  now have more informative error messages when some of the inputs have
  nested data frames that are not convergent:

      df1 <- tibble(foo = tibble(bar = tibble(x = 1:3, y = letters[1:3])))
      df2 <- tibble(foo = tibble(bar = tibble(x = 1:3, y = 4:6)))

      vec_rbind(df1, df2)
      #> Error: No common type for `..1$foo$bar$y` <character> and `..2$foo$bar$y` <integer>.

- [`vec_cbind()`](https://vctrs.r-lib.org/dev/reference/vec_bind.md) now
  turns named data frames to packed columns.

  ``` r
  data <- tibble::tibble(x = 1:3, y = letters[1:3])
  data <- vec_cbind(data, packed = data)
  data
  # A tibble: 3 x 3
        x y     packed$x $y
    <int> <chr>    <int> <chr>
  1     1 a            1 a
  2     2 b            2 b
  3     3 c            3 c
  ```

  Packed data frames are nested in a single column. This makes it
  possible to access it through a single name:

  ``` r
  data$packed
  # A tibble: 3 x 2
        x y
    <int> <chr>
  1     1 a
  2     2 b
  3     3 c
  ```

  We are planning to use this syntax more widely in the tidyverse.

- New [`vec_is()`](https://vctrs.r-lib.org/dev/reference/vec_assert.md)
  function to check whether a vector conforms to a prototype and/or a
  size. Unlike
  [`vec_assert()`](https://vctrs.r-lib.org/dev/reference/vec_assert.md),
  it doesn’t throw errors but returns `TRUE` or `FALSE`
  ([\#79](https://github.com/r-lib/vctrs/issues/79)).

  Called without a specific type or size,
  [`vec_assert()`](https://vctrs.r-lib.org/dev/reference/vec_assert.md)
  tests whether an object is a data vector or a scalar. S3 lists are
  treated as scalars by default. Implement a `vec_is_vector()` for your
  class to override this property (or derive from `vctrs_vctr`).

- New
  [`vec_order()`](https://vctrs.r-lib.org/dev/reference/vec_order.md)
  and [`vec_sort()`](https://vctrs.r-lib.org/dev/reference/vec_order.md)
  for ordering and sorting generalised vectors.

- New `.names_to` parameter for
  [`vec_rbind()`](https://vctrs.r-lib.org/dev/reference/vec_bind.md). If
  supplied, this should be the name of a column where the names of the
  inputs are copied. This is similar to the `.id` parameter of
  [`dplyr::bind_rows()`](https://dplyr.tidyverse.org/reference/bind_rows.html).

- New
  [`vec_seq_along()`](https://vctrs.r-lib.org/dev/reference/vec_seq_along.md)
  and
  [`vec_init_along()`](https://vctrs.r-lib.org/dev/reference/vec_seq_along.md)
  create useful sequences
  ([\#189](https://github.com/r-lib/vctrs/issues/189)).

- [`vec_slice()`](https://vctrs.r-lib.org/dev/reference/vec_slice.md)
  now preserves character row names, if present.

- New `vec_split(x, by)` is a generalisation of
  [`split()`](https://rdrr.io/r/base/split.html) that can divide a
  vector into groups formed by the unique values of another vector.
  Returns a two-column data frame containing unique values of `by`
  aligned with matching `x` values
  ([\#196](https://github.com/r-lib/vctrs/issues/196)).

### Other features and bug fixes

- Using classed errors of class `"vctrs_error_assert"` for failed
  assertions, and of class `"vctrs_error_incompatible"` (with subclasses
  `_type`, `_cast` and `_op`) for errors on incompatible types
  ([\#184](https://github.com/r-lib/vctrs/issues/184)).

- Character indexing is now only supported for named objects, an error
  is raised for unnamed objects
  ([\#171](https://github.com/r-lib/vctrs/issues/171)).

- Predicate generics now consistently return logical vectors when passed
  a `vctrs_vctr` class. They used to restore the output to their input
  type ([\#251](https://github.com/r-lib/vctrs/issues/251)).

- [`list_of()`](https://vctrs.r-lib.org/dev/reference/list_of.md) now
  has an [`as.character()`](https://rdrr.io/r/base/character.html)
  method. It uses
  [`vec_ptype_abbr()`](https://vctrs.r-lib.org/dev/reference/vec_ptype_full.md)
  to collapse complex objects into their type representation
  (tidyverse/tidyr#654).

- New
  [`stop_incompatible_size()`](https://vctrs.r-lib.org/dev/reference/vctrs-conditions.md)
  to signal a failure due to mismatched sizes.

- New `validate_list_of()`
  ([\#193](https://github.com/r-lib/vctrs/issues/193)).

- [`vec_arith()`](https://vctrs.r-lib.org/dev/reference/vec_arith.md) is
  consistent with base R when combining `difftime` and `date`, with a
  warning if casts are lossy
  ([\#192](https://github.com/r-lib/vctrs/issues/192)).

- [`vec_c()`](https://vctrs.r-lib.org/dev/reference/vec_c.md) and
  [`vec_rbind()`](https://vctrs.r-lib.org/dev/reference/vec_bind.md) now
  handle data.frame columns properly
  ([@yutannihilation](https://github.com/yutannihilation),
  [\#182](https://github.com/r-lib/vctrs/issues/182)).

- `vec_cast(x, data.frame())` preserves the number of rows in `x`.

- [`vec_equal()`](https://vctrs.r-lib.org/dev/reference/vec_equal.md)
  now handles missing values symmetrically
  ([\#204](https://github.com/r-lib/vctrs/issues/204)).

- [`vec_equal_na()`](https://vctrs.r-lib.org/dev/reference/vec_equal_na.md)
  now returns `TRUE` for data frames and records when every component is
  missing, not when *any* component is missing
  ([\#201](https://github.com/r-lib/vctrs/issues/201)).

- [`vec_init()`](https://vctrs.r-lib.org/dev/reference/vec_init.md)
  checks input is a vector.

- [`vec_proxy_compare()`](https://vctrs.r-lib.org/dev/reference/vec_proxy_compare.md)
  gains an experimental `relax` argument, which allows data frames to be
  orderable even if all their columns are not
  ([\#210](https://github.com/r-lib/vctrs/issues/210)).

- [`vec_size()`](https://vctrs.r-lib.org/dev/reference/vec_size.md) now
  works with positive short row names. This fixes issues with data
  frames created with jsonlite
  ([\#220](https://github.com/r-lib/vctrs/issues/220)).

- `vec_slice<-` now has a
  [`vec_assign()`](https://vctrs.r-lib.org/dev/reference/vec_slice.md)
  alias. Use
  [`vec_assign()`](https://vctrs.r-lib.org/dev/reference/vec_slice.md)
  when you don’t want to modify the original input.

- [`vec_slice()`](https://vctrs.r-lib.org/dev/reference/vec_slice.md)
  now calls
  [`vec_restore()`](https://vctrs.r-lib.org/dev/reference/vec_proxy.md)
  automatically. Unlike the default `[` method from base R, attributes
  are preserved by default.

- [`vec_slice()`](https://vctrs.r-lib.org/dev/reference/vec_slice.md)
  can correct slice 0-row data frames
  ([\#179](https://github.com/r-lib/vctrs/issues/179)).

- New
  [`vec_repeat()`](https://vctrs.r-lib.org/dev/reference/vec_repeat.md)
  for repeating each element of a vector the same number of times.

- `vec_type2(x, data.frame())` ensures that the returned object has
  names that are a length-0 character vector.
