context("xdate.report")

test.xdate.report <- function() {

    data(co021, package = "dplR", envir = environment())
    ## the fault planted in the crossdating examples
    dat <- co021
    x <- dat$"641143"
    names(x) <- rownames(dat)
    dat$"641143" <- delete.ring(x, year = 1500)
    rpt <- xdate.report(dat, check = FALSE)
    txt <- format(rpt)
    s <- rpt$stats

    test_that("the planted missing ring is flagged B at lag -1 before 1500", {
        fl <- rpt$flags["641143", ]
        bins <- rpt$crs$bins
        tested <- !is.na(rpt$crs$spearman.rho["641143", ])
        before <- tested & bins[, 2] < 1500
        after <- tested & bins[, 1] >= 1500
        expect_true(sum(before) >= 5)
        expect_true(all(fl[before] == "B"))
        expect_true(all(rpt$crs$best.lag["641143", before] == -1))
        expect_true(all(fl[after] == ""))
        ## and nothing else in co021 is flagged
        expect_true(all(rpt$flags[rownames(rpt$flags) != "641143", ] == ""))
        expect_equal(s$n.flag[s$series == "641143"], sum(before))
    })

    test_that("the flagged table has one row per flag, matching the matrix", {
        fs <- rpt$flagged
        expect_s3_class(fs, "data.frame")
        expect_equal(nrow(fs), sum(rpt$flags != ""))
        expect_true(all(fs$series == "641143"))
        expect_true(all(fs$flag == "B"))
        expect_true(all(fs$best.lag == -1))
        expect_true(all(fs$to < 1500))
        expect_equal(fs$gain, fs$r.lag - fs$r.dated)
        expect_identical(rownames(fs), as.character(seq_len(nrow(fs))))
        ## nothing flagged: no rows, but the columns keep their types
        r0 <- xdate.report(co021, check = FALSE)
        expect_equal(nrow(r0$flagged), 0L)
        expect_identical(vapply(r0$flagged, class, ""),
                         vapply(fs, class, ""))
        ## nothing crossdated (two series, no master): NULL, like the flags
        r1 <- xdate.report(co021[, 1:2], check = FALSE)
        expect_null(r1$flags)
        expect_null(r1$flagged)
        expect_true("flagged" %in% names(r1))
    })

    test_that("the letters are the ones corr.rwl.seg() implies", {
        crs <- rpt$crs
        B <- !is.na(crs$best.lag) & crs$best.lag != 0
        A <- !is.na(crs$best.lag) & crs$best.lag == 0 & crs$p.val >= 0.01
        expect_identical(rpt$flags == "B", B)
        expect_identical(rpt$flags == "A", A)
        ## Pearson: p.val >= pcrit is exactly r under the printed critical r
        ok <- !is.na(crs$best.lag) & crs$best.lag == 0
        expect_identical(A[ok], crs$spearman.rho[ok] < rpt$settings$r.crit)
        expect_equal(rpt$settings$r.crit, 0.3281, tolerance = 1e-4)
    })

    test_that("the unfiltered statistics are the measurements' own", {
        y <- co021$"642114"
        y <- y[!is.na(y)]
        i <- which(s$series == "642114")
        expect_equal(s$n.years[i], length(y))
        expect_equal(s$mean.msmt[i], mean(y))
        expect_equal(s$max.msmt[i], max(y))
        expect_equal(s$sd.msmt[i], sd(y))
        expect_equal(s$sens[i], sens1(y))
        expect_equal(s$ar1.msmt[i], cor(y[-length(y)], y[-1]))
        expect_equal(s$corr[i], unname(rpt$crs$overall["642114", 1]))
    })

    test_that("the report says what made it", {
        expect_true(any(grepl(paste0("Report generated using dplR ",
                                     packageVersion("dplR")), txt,
                              fixed = TRUE)))
        expect_true(any(grepl("32-year smoothing spline", txt)))
        expect_true(any(grepl("critical r = 0.3281", txt, fixed = TRUE)))
        expect_true(any(grepl("dplR filtered", txt, fixed = TRUE)))
        ## the flagged segments are listed with their lag
        expect_true(any(grepl("^ +4 641143 +1450 1499 +B .* -1 ", txt)))
    })

    test_that("a file path gives the file name and its checksum", {
        fn <- tempfile(fileext = ".rwl")
        on.exit(unlink(fn))
        suppressWarnings(write.tucson(co021[, 1:5], fn))
        r <- xdate.report(fn, check = FALSE)
        expect_identical(r$provenance$file.md5,
                         digest::digest(file = fn, algo = "md5"))
        expect_true(any(grepl(r$provenance$file.md5, format(r), fixed = TRUE)))
    })

    test_that("hard inputs give a report, not an error", {
        skip_on_cran()
        ## two series: no master, descriptive statistics only
        r <- xdate.report(co021[, 1:2], check = FALSE)
        expect_null(r$flags)
        expect_true(any(grepl("at least 3 are needed", format(r))))
        ## a short record: the segment is shortened, and the report says so
        r <- xdate.report(co021[as.character(1900:1963), ], check = FALSE)
        expect_equal(r$settings$seg.used, 32)
        expect_true(any(grepl("reduced from 50 to 32", format(r))))
        ## a series whose spline goes below zero is refitted to log
        ## widths, crossdated, and named in one note with no warning
        d <- co021
        ok <- which(!is.na(d[[5]]))
        d[ok, 5] <- 0
        d[ok[100:101], 5] <- 3
        ## (the run of zeros raises other warnings; only the log-spline
        ## one should be kept inside the report)
        logw <- FALSE
        withCallingHandlers(r <- xdate.report(d, check = FALSE),
                            dplR.log.spline = function(w) logw <<- TRUE,
                            warning = function(w) invokeRestart("muffleWarning"))
        expect_false(logw)
        expect_true(r$stats$crossdated[5])
        expect_identical(r$settings$log.spline, names(co021)[5])
        expect_equal(sum(grepl("fitted to log widths", r$notes)), 1)
        ## a series the spline cannot take is left out, and named
        d <- co021
        d[as.character(1800:1805), 3] <- NA
        r <- xdate.report(d, check = FALSE)
        expect_identical(r$excluded$series, names(co021)[3])
        expect_false(r$stats$crossdated[3])
        expect_true(all(r$stats$crossdated[-3]))
        expect_true(any(grepl("internal NA", format(r))))
    })

    test_that("a short record also gets a whole-series test", {
        ## a record long enough for the segment: no whole-series test
        expect_null(rpt$series.test)
        expect_false(any(grepl("WHOLE-SERIES TEST", txt, fixed = TRUE)))
        expect_false(any(grepl("problem series", txt, fixed = TRUE)))
        ## 64 years cannot hold 50-year segments
        r <- xdate.report(co021[as.character(1900:1963), ], check = FALSE)
        wt <- r$series.test
        expect_s3_class(wt, "data.frame")
        expect_identical(wt$series, r$stats$series[r$stats$crossdated])
        expect_equal(wt$corr, r$stats$corr[r$stats$crossdated])
        ## n is the years correlated, so at most the series' length
        expect_true(all(wt$n <= r$stats$n.years[r$stats$crossdated]))
        ## the critical r is for each series' own length
        tq <- qt(1 - 0.01, wt$n - 2)
        expect_equal(wt$r.crit, tq / sqrt(wt$n - 2 + tq^2))
        expect_identical(wt$low, wt$p.val >= 0.01)
        ## with Pearson the flag and the printed critical value agree
        expect_identical(wt$low, wt$corr < wt$r.crit)
        tx <- format(r)
        expect_true(any(grepl("WHOLE-SERIES TEST", tx, fixed = TRUE)))
        expect_match(grep("Number problem series", tx, value = TRUE),
                     sprintf("%d of %d", sum(wt$low), nrow(wt)), fixed = TRUE)
        expect_match(grep("Pct problem series", tx, value = TRUE),
                     formatC(100 * mean(wt$low), format = "f", digits = 2),
                     fixed = TRUE)
        expect_true(any(grepl("shorter than twice the 50-year segment", tx,
                              fixed = TRUE)))
        expect_true(any(grepl("## Whole-series test",
                              format(r, type = "markdown"), fixed = TRUE)))
        expect_true(any(grepl("<h2>Whole-series test</h2>",
                              format(r, type = "html"), fixed = TRUE)))
        ## a weak series is flagged low: one series replaced by noise
        set.seed(1)
        d <- co021[as.character(1900:1963), ]
        d[[1]] <- runif(nrow(d), 0.5, 1.5)
        r <- xdate.report(d, check = FALSE)
        expect_true(r$series.test$low[1])
    })

    test_that("a B flag that is weak at every lag is marked as such", {
        ## the planted missing ring crossdates at -1: not weak
        fs <- rpt$flagged
        expect_true(all(fs$flag == "B"))
        expect_false(any(fs$weak))
        expect_false(any(grepl("weak at every lag", txt[grep("problem segments", txt)])))
        ## wa082: every B wins only among weak correlations
        data(wa082, package = "dplR", envir = environment())
        r <- xdate.report(wa082, check = FALSE)
        fs <- r$flagged
        B <- fs$flag == "B"
        expect_true(any(B))
        expect_identical(fs$weak, B & fs$r.lag < r$settings$r.crit)
        expect_true(all(fs$weak[B]))
        expect_true(all(fs$note[fs$weak] == "weak at every lag"))
        expect_match(grep("problem segments", format(r), value = TRUE)[1],
                     sprintf("%d of the B weak at every lag", sum(B)), fixed = TRUE)
        expect_true(any(grepl("weak at every lag", format(r, type = "markdown"),
                              fixed = TRUE)))
    })

    test_that("summary averages are weighted by years, as COFECHA's are", {
        w <- s$n.years
        sd.line <- grep("Avg standard deviation", txt, value = TRUE)
        expect_match(sd.line, formatC(sum(s$sd.msmt * w) / sum(w),
                                      format = "f", digits = 3),
                     fixed = TRUE)
        ic.line <- grep("Series intercorrelation", txt, value = TRUE)
        expect_match(ic.line, formatC(sum(s$corr * w) / sum(w),
                                      format = "f", digits = 3),
                     fixed = TRUE)
    })

    test_that("write.xdate.report saves text or Markdown by file name", {
        fn <- tempfile(fileext = ".txt")
        fn.md <- tempfile(fileext = ".md")
        on.exit(unlink(c(fn, fn.md)))
        write.xdate.report(rpt, fn)
        write.xdate.report(rpt, fn.md)
        expect_identical(readLines(fn), txt)
        md <- readLines(fn.md)
        expect_identical(md, format(rpt, type = "markdown"))
        expect_match(md[1], "^# COFECHA-style crossdating report")
        expect_true("## Correlation of series by segments" %in% md)
        expect_true("## Descriptive statistics" %in% md)
        ## flagged cells are bold, and the flagged table lists the lag
        n.B <- sum(rpt$flags == "B")
        expect_equal(sum(lengths(regmatches(md, gregexpr("\\*\\*-?\\.[0-9]{2} B\\*\\*", md)))),
                     n.B)
        expect_true(any(grepl("^\\| 4 \\| 641143 \\| 1450-1499 \\| B \\| .* \\| -1 \\|",
                              md)))
        ## the COFECHA part numbers are gone from both
        expect_false(any(grepl("PART [0-9]", c(txt, md))))
        ## type overrides the file name
        write.xdate.report(rpt, fn, type = "markdown")
        expect_identical(readLines(fn), md)
    })

    test_that("write.xdate.report saves HTML, escaped and with the flags shaded", {
        fn <- tempfile(fileext = ".html")
        on.exit(unlink(fn))
        write.xdate.report(rpt, fn)
        h <- readLines(fn)
        expect_identical(h, format(rpt, type = "html"))
        expect_identical(h[1], "<!DOCTYPE html>")
        expect_identical(h[length(h)], "</html>")
        expect_true(any(grepl("<h2>Correlation of series by segments</h2>", h,
                              fixed = TRUE)))
        expect_true(any(grepl(paste0("Report generated using dplR ",
                                     packageVersion("dplR")), h, fixed = TRUE)))
        ## one shaded cell per B in the segment table, one in the flagged list
        n.B <- sum(rpt$flags == "B")
        expect_equal(sum(lengths(regmatches(h, gregexpr("class=\"num flagB\"", h)))),
                     n.B)
        expect_equal(sum(lengths(regmatches(h, gregexpr("class=\"flagB\"", h)))),
                     n.B)
        ## text from the data is escaped
        r2 <- rpt
        r2$title <- "a <b> & c"
        h2 <- format(r2, type = "html")
        expect_true(any(grepl("a &lt;b&gt; &amp; c", h2, fixed = TRUE)))
        expect_false(any(grepl("a <b> & c", h2, fixed = TRUE)))
        ## weak B flags carry their own class
        data(wa082, package = "dplR", envir = environment())
        hw <- format(xdate.report(wa082, check = FALSE), type = "html")
        expect_true(any(grepl("class=\"num flagB weak\"", hw, fixed = TRUE)))
        ## .htm counts too, and type overrides the extension
        fn2 <- tempfile(fileext = ".htm")
        on.exit(unlink(fn2), add = TRUE)
        write.xdate.report(rpt, fn2)
        expect_identical(readLines(fn2), h)
        write.xdate.report(rpt, fn2, type = "text")
        expect_identical(readLines(fn2), txt)
    })

    test_that("the rwl.check() findings are included", {
        r <- xdate.report(dat)
        expect_s3_class(r$check, "rwl.check")
        expect_true(any(grepl("DATA CHECKS", format(r), fixed = TRUE)))
    })
}
test.xdate.report()

test_that("xdate.report runs without prewhitening under the default AR cap", {
  data(co021)
  r <- xdate.report(co021, prewhiten = FALSE)
  expect_true(all(r$stats$crossdated))
  expect_gt(sum(r$stats$n.seg), 0)
})
