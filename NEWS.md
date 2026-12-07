# dplR 1.9.1

* `caps()` and `ads()` returned memory that was never set as a fitted curve when given a series of 3 values. The spline needs at least 4; given 3 it reported an error code, which neither function checked for. Both now stop with a message. Their check for the spline's other failure, a band matrix that is not positive definite, never matched and now stops too. A series of 3 values reached `caps()` through the crossdating functions' `nyrs` spline, which now also needs 4 values. Found by CRAN's valgrind check.
* `caps()` and `ads()` stop on a series longer than 9003 values, the most the spline's work arrays hold. `caps()` had no limit and `ads()` allowed 10,000, so a longer series wrote past the end of those arrays.

# dplR 1.9.0

ChangeLog has the full record, with the reasons for each change.

## Changes that can alter results or break code

* `ssf()` with indices by division now puts each signal-free series back on its mean by a ratio, as CRUST does. It used to add a constant, which could push narrow rings below zero and stop the function. Every `ssf()` chronology made by division changes, and there is no option to get the old one; use dplR 1.8.0 to reproduce one.
* `ssf()` gains `pos.slope`, default `FALSE` as in `detrend()`. It used to fit the age-dependent spline with `pos.slope = TRUE`, so chronologies made with `method = "AgeDepSpline"` change. `pos.slope = TRUE` gives the old curves.
* `ssf(return.info = TRUE)` returns a plain list. It had class `"crn"`. Code that takes elements out with `$` or `[[` is unaffected.
* `powt()` defaults to `method = "cook"`, a power for each series. The old default, `"universal"`, is still available. With `"cook"`, a series whose fitted power is at or below zero is now logged (it used the absolute value), and `return.power = TRUE` returns the signed power. The guess at the measurement precision no longer moves with one odd value, such as a filled ring.
* `chron.ars()` builds the ARSTAN chronology from the residual chronology, as Cook (1985) describes. The `ars` column changes for every data set; `std` and `res` do not.
* `xdate.floater()` defaults now match `xdate.report()`: a 32-year spline, an AR order of at most 3 and Pearson's correlation. With the Hanning filter (`n`) it placed floaters `n/2` years too early; that is fixed.
* The crossdating functions fit their `nyrs` spline to log widths, with a warning, where the ratio fails at the end of a short series that falls steeply. Those series used to stop the function or pass with a very large index.
* `strip.rwl()` detrends raw widths once, with a spline of `nyrs` years (default 20), where it applied a 20-year and then a 200-year spline. Indices differ in the third decimal place or beyond. Indices (class `"rwi"`) are now stripped as they are.
* `read.tucson()` honors a stop marker written past column 72. Such a 0.001 mm series was read as 0.01 mm, ten times too large. No ITRDB file has this layout.
* `fill.internal.NA()` returns the class it was given, `treeMean()` returns class `"rwi"` when given indices, and `bakker()` returns data frames, its areas of class `"bai"`. They used to return a plain data.frame, class `"rwl"` and matrices.
* `rwl.report()` is deprecated. `rwl.check()` now opens with the same description of the collection.

## New features

* `sim.collection()` simulates a tree-ring collection from Cook's linear aggregate model, with dating errors planted in it, and returns each simulated component beside the widths, so a method can be checked against a known answer. It is the simulator in the Learning to Love dplR book.
* `read.pos()` reads CooRecorder `.pos` files, and `read.rwl(format = "pos")` recognizes them. `yrs.to.pith()` estimates a pith offset for `rcs()` from the distance to pith.
* `powt(boxcox = TRUE)` returns the power transform in Box-Cox form, and `ssf(difference = TRUE)` now runs on input below zero. On 5,067 ITRDB ring-width collections, `ssf()` by subtraction after this transform converged for about 99%, against 57% by division with the age-dependent spline at the defaults.
* `ssf()` gains `curve.floor`, `crn.guard`, `biweight` and `return.unconverged`. With them it follows CRUST's steps; the help page gives the settings. Its errors name the series, years and cause, and a series with gaps inside it is refused before any fitting.
* `rwl.meta()` returns the metadata an rwl, rwi or bai object carries. New data set `me044`, eastern hemlock at Howland Forest, Maine, with a full ITRDB header.
* `rwl.check()` gains `RWL_SERIES_SCALE`, for a series about ten times too wide or narrow, `RWL_ZERO_RUN`, for a long run of filler zeros, and `RWL_NO_STOP_MARKER`. `read.tucson()` warns when a series has no stop marker.
* `insert.ring()` and `delete.ring()` work on a whole `rwl` object. `fill.internal.NA()` gains `series` and `fill = "Chron"`, which estimates a missing ring from the other series.
* `caps()` and the crossdating functions take a negative `nyrs` as a percent of the series length, as ARSTAN and dplPy do: `nyrs = -67` is a 67% spline.
* `xdate.report()` adds a whole-series test on a record shorter than twice `seg.length`.
* `morlet()` gains `lag1`, the lag-one autocorrelation of the noise its significance levels test against. The default, 0, keeps the old test against white noise.
* `summary()` of ring-width indices lists indices far above the rest of their series, which usually mark a growth curve near zero at an end.
* `write.tucson()` warns when it rounds values to `prec`.
* `kalman.ar()` and `kalman.spec()`, for evolutive spectra, are new and experimental.
* `plot.crn()` gains `xlab` and `ylab` and passes `...` on to `plot()`.
* `corr.rwl.seg()` is about three times faster and `interseries.cor()` four to six times faster on large collections.
* `i.detrend()` points to the iDetrend app (<https://github.com/OpenDendro/iDetrend>). It works as before.

# dplR 1.8.0

A large release. This file lists what users need to know; the ChangeLog
has the full record, with the reasons for each change.

## Changes that can alter results or break code

* `read.tucson()` is new, and no longer fills gaps inside a series with
  zeros. A gap is now `NA`, so `detrend()` and other functions that
  reject `NA` inside a series stop on such data until the gap is filled
  on purpose. `fill.internal.NA = 0` reproduces the old values. The old
  reader is kept as `read.tucson.legacy()`.
* `detrend()` and `detrend.series()` now default to `method = "Spline"`.
  The old default ran every method and returned a list, not indices.
  Code that relied on it must now name the methods.
* `detrend()` with one method, `rcs()`, `cms()` and `i.detrend()` now
  return class `"rwi"` (ring-width indices). This used to be a plain
  data.frame, or class `"rwl"` for `rcs()`, `cms()` and `i.detrend()`.
  The values are unchanged.
* `bai.in()` and `bai.out()` now return class `"bai"` (basal area
  increment). They used to return class `"rwl"`. The areas are
  unchanged.
* Functions now warn when given the wrong kind of series. Those that
  want ring widths (`detrend()`, `rcs()`, `bai.in()`, `rwl.report()`,
  ...) warn on class `"rwi"`. Those that want indices (`chron()`,
  `rwi.stats()`, `sss()`, ...) warn on class `"rwl"`. Indices read
  from a file come back as `"rwl"`; label them with `as.rwi()`.
* `detrend()`, `rcs()`, `cms()`, `i.detrend()`, `interseries.cor()`,
  `corr.rwl.seg()` and `subset()` drop series with no values, with a
  message naming them. Before, they stopped or kept a column of `NA`.
* Data that can be negative, such as indices from
  `detrend(difference = TRUE)`, are no longer sign-flipped when
  normalized. That flipping gave wrong rbar, EPS and interseries
  correlations (GitHub issue 22). Results for ring widths and ratio
  indices are unchanged.
* `detrend.series(difference = TRUE)` now uses fitted curves that go
  below zero as they are, instead of swapping them for a simpler fit.
* `caps()` stops on a series containing `NA`. Before, it returned all
  `NA`.
* Some first arguments were renamed: `chron(x)` and `chron.ars(x)` are
  now `rwi`, and `sgc(x)` is now `rwl`. Calls that named the argument
  `x =` must change.
* `nyrs` and `ar.order.max` were added to the crossdating and
  statistics functions, next to `n` and `prewhiten`. Arguments after
  them passed by position now shift. An old call that shifts stops with
  an error; none silently changes meaning.
* `csv2rwl()` is deprecated in favor of `read.sheet()`, and may refuse
  files it used to accept wrongly.

## New features

* `rwl.check()` looks for defects in a collection (duplicate or empty
  series, gaps, zeros, units errors, dating errors) and returns them as
  rows with stable IDs, for one file or a whole archive.
* `xdate.report()` and `write.xdate.report()` produce a COFECHA-style
  crossdating report, with A and B flags and the lag and correlation
  gain for each flagged segment.
* `corr.rwl.seg()` gains `lag.max`. It tests each segment at shifted
  dates and returns the best lag. Negative lags mean missing rings, as
  in COFECHA.
* `read.sheet()` and `write.sheet()` read and write spreadsheet-shaped
  files (years down, series across, or long format). `read.rwl()` uses
  them for csv.
* The readers handle files that are not valid UTF-8, and
  `read.tucson()` records what it saw in a provenance record that
  travels with the data.
* The `"rwi"` class has `summary()`, which gives collection statistics
  and flags series that don't fit, and `plot(x, plot.type = "image")`,
  which shows trend left in by detrending.
* The `"bai"` class has `as.bai()` and methods for `[`, `subset()`,
  `time()`, `window()`, `summary()` and `plot()`. `chron()`,
  `detrend()` and the crossdating functions take it without a warning;
  functions that want ring widths warn.
* `window()` methods for `rwl`, `rwi`, `bai` and `crn` objects:
  `window(x, 1800, 1900)`.
* `[` and `subset()` methods for `rwl` and `rwi` objects keep the class
  and the records, and trim years no series covers.
* A new vignette, "Getting Started with dplR".
