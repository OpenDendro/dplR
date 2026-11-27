context("read.pos")
## Fixtures in pos/ are Kevin Anchukaitis's dplPy test files (from Colin
## Maher's modendro testing), with the licensee names, email addresses and
## drive paths in the headers replaced. The coordinate blocks are unchanged.

pos.dir <- test_path("pos")
pos.file <- function(f) file.path(pos.dir, f)
quiet <- function(expr) suppressWarnings(suppressMessages(expr))

## Write a synthetic .pos file and return its path.
write.pos <- function(points, header = NULL, name = "SYN01A",
                      dir = tempfile()) {
    if (is.null(header))
        header <- c("#DENDRO (Cybis Dendro program compatible format)",
                    "#DPI 2400.0",
                    "#All coordinates in millimeters (mm)",
                    "SCALE 1",
                    "#C DATED 2000",
                    "#C CooRecorder=9.8.1;")
    dir.create(dir, showWarnings = FALSE)
    f <- file.path(dir, paste0(name, ".pos"))
    writeLines(c(header, points), f)
    f
}
## boundaries on a straight line at x = 0, 1, 3, 6: widths 1, 2, 3
simple.pts <- c("0,0", "1,0", "3,0", "6,0")

test_that("ring widths match dplPy's read_pos to rounding error", {
    p <- quiet(read.pos(pos.dir))
    ## per-series totals from dplPy read_pos() on the same files, Nov 2026
    py <- c(complex_test = 50.2701822934, erroneous_order = 54.7078964838,
            false_erroneous_order = 64.3169820712,
            muchos_multis = 36.1043507354, simple_test = 27.3032524654,
            very_simple_seaswood_test = 27.2558642667)
    expect_equal(colSums(p$rwl, na.rm = TRUE)[names(py)], py,
                 tolerance = 1e-9)
    expect_s3_class(p$rwl, "rwl")
})

test_that("a planted series is recovered and dated from the bark inward", {
    p <- read.pos(write.pos(simple.pts))
    expect_equal(row.names(p$rwl), c("1998", "1999", "2000"))
    expect_equal(p$rwl$SYN01A, c(3, 2, 1))
})

test_that("simple_test agrees with CooRecorder's own radius and pith distance", {
    p <- quiet(read.pos(pos.file("simple_test.pos")))
    i <- p$info
    expect_equal(max(as.numeric(row.names(p$rwl))), 2022)
    expect_true(all(p$rwl$simple_test > 0))
    expect_lt(abs(i$radius - i$radius.file) / i$radius.file, 0.02)
    expect_lt(abs(i$d2pith - i$d2pith.file), 0.1)
    expect_equal(i$comment, "1980 LA")
})

test_that("the jump in a multipoint line is not counted", {
    ## the second pair jumps 10 mm sideways; widths stay 1, 2, 3
    p <- read.pos(write.pos(c("0,0", "1,0  1,10", "3,10", "6,10")))
    expect_equal(rev(p$rwl$SYN01A), c(1, 2, 3))
    expect_true(all(c("multi1", "multi2") %in% p$coords$type))
})

test_that("#ZEROn gives n zero-width rings", {
    p <- read.pos(write.pos(c("0,0", "1,0 #ZERO2", "3,0")))
    expect_equal(rev(p$rwl$SYN01A), c(1, 0, 0, 2))
    p <- quiet(read.pos(pos.file("complex_test.pos")))
    expect_equal(sum(p$rwl$complex_test == 0, na.rm = TRUE), 1L)
})

test_that("a crack is measured around, not through", {
    ## two gap points: keep 1 -> 1.5, drop 1.5 -> 2.5, keep 2.5 -> 4
    p <- read.pos(write.pos(c("0,0", "1,0", "D1.5,0 #%gap", "D2.5,0 #%gap",
                              "4,0")))
    expect_equal(rev(p$rwl$SYN01A), c(1, 0.5 + 1.5))
    ## one gap point: keep 1 -> 2, drop 2 -> 4
    p <- read.pos(write.pos(c("0,0", "1,0", "D2,0 #%gap", "4,0")))
    expect_equal(rev(p$rwl$SYN01A), c(1, 1))
})

test_that("earlywood plus latewood equals the ring", {
    p <- read.pos(write.pos(c("0,0", "D0.3,0 #W#", "1,0", "3,0",
                              "D3.5,0 #W#", "6,0")))
    expect_equal(rev(p$lw$SYN01A), c(0.3, NA, 0.5))
    expect_equal(rev(p$ew$SYN01A), c(0.7, NA, 2.5))
    for (f in c("very_simple_seaswood_test.pos", "complex_test.pos")) {
        p <- quiet(read.pos(pos.file(f)))
        s <- names(p$ew)
        expect_equal(p$ew[[s]] + p$lw[[s]],
                     ifelse(is.na(p$ew[[s]]), NA, p$rwl[[s]]))
    }
    ## complex_test has rings where a crack follows the seasonwood point
    ## (1861, 1883). dplPy left the earlywood after the crack out of ew.
    p <- quiet(read.pos(pos.file("complex_test.pos")))
    yr <- c("1861", "1883")
    expect_equal(p$ew[yr, 1] + p$lw[yr, 1], p$rwl[yr, "complex_test"])
})

test_that("more than one seasonwood point in a ring gives NA and a warning", {
    f <- write.pos(c("0,0", "D0.2,0 #W#", "D0.5,0 #W#", "1,0",
                     "D1.5,0 #W#", "3,0"))
    expect_warning(p <- read.pos(f), "more than one seasonwood point")
    expect_true(is.na(p$ew["2000", 1]))
    expect_equal(p$ew["1999", 1] + p$lw["1999", 1], 2)
})

test_that("points after the innermost boundary are dropped with a warning", {
    ## a W and a gap point stranded inside the last boundary: widths unchanged
    f <- write.pos(c(simple.pts, "D6.5,0 #W#", "D7,0 #%gap"))
    expect_warning(p <- read.pos(f), "2 seasonwood or crack points follow")
    expect_equal(rev(p$rwl$SYN01A), c(1, 2, 3))
    ## erroneous_order ends with 63 W points saved out of order
    expect_warning(p <- read.pos(pos.file("erroneous_order.pos")),
                   "erroneous_order: 63 seasonwood or crack points")
    expect_equal(min(as.numeric(row.names(p$rwl))), 1960)
    ## no warning for a clean file
    expect_silent(read.pos(write.pos(simple.pts)))
})

test_that("a directory is read and unreadable files are listed", {
    expect_warning(p <- read.pos(pos.dir), "2 of 8")
    expect_equal(ncol(p$rwl), 6L)
    expect_setequal(basename(p$not.read$file), c("broken.pos", "old_file.pos"))
    expect_match(p$not.read$reason[basename(p$not.read$file) == "old_file.pos"],
                 "7.7")
})

test_that("files that cannot be read safely are refused with a reason", {
    hdr <- function(drop = NULL, add = NULL) {
        h <- c("#DENDRO (Cybis Dendro program compatible format)",
               "#All coordinates in millimeters (mm)", "SCALE 1",
               "#C DATED 2000", "#C CooRecorder=9.8.1;")
        c(setdiff(h, drop), add)
    }
    reason <- function(...) {
        e <- tryCatch(read.pos(write.pos(...)), error = conditionMessage)
        expect_true(is.character(e))
        e
    }
    expect_match(reason(simple.pts,
                        hdr(drop = "#All coordinates in millimeters (mm)")),
                 "millimeters")
    expect_match(reason(simple.pts, hdr(drop = "SCALE 1", add = "SCALE 2")),
                 "SCALE")
    expect_match(reason(c("0,0", "1,0", "3;0", "6,0"), hdr()),
                 "not a coordinate line")
    expect_match(reason(simple.pts,
                        hdr(drop = "#C CooRecorder=9.8.1;",
                            add = "#C CooRecorder=7.7 TEST;")),
                 "before 7.8")
    expect_match(reason("0,0", hdr()), "fewer than two")
})

test_that("a two-digit major version is not taken as older than 7.8", {
    h <- c("#DENDRO (Cybis Dendro program compatible format)",
           "#All coordinates in millimeters (mm)", "SCALE 1",
           "#C DATED 2000", "#C CooRecorder=10.0.1;")
    p <- read.pos(write.pos(simple.pts, h))
    expect_equal(p$info$coo.version, "10.0.1")
})

test_that("undated files go to $floating with relative years", {
    d <- tempfile()
    write.pos(simple.pts, name = "DATED01", dir = d)
    write.pos(simple.pts, name = "FLOAT01", dir = d,
              header = c("#DENDRO (Cybis Dendro program compatible format)",
                         "#All coordinates in millimeters (mm)", "SCALE 1",
                         "#C CooRecorder=9.8.1;"))
    expect_warning(p <- read.pos(d), "FLOAT01")
    expect_equal(names(p$rwl), "DATED01")
    expect_equal(names(p$floating), "FLOAT01")
    expect_equal(row.names(p$floating), c("-2", "-1", "0"))
    ## read.rwl() returns one rwl, so the floating series is left out, by name
    expect_warning(r <- read.rwl(d, format = "pos"), "left out: FLOAT01")
    expect_equal(names(r), "DATED01")
})

test_that("read.rwl detects a .pos file and returns its ring widths", {
    expect_equal(dplR:::sniff.rwl(pos.file("simple_test.pos"))$format, "pos")
    r <- quiet(capture.output(x <- read.rwl(pos.file("simple_test.pos"))))
    expect_s3_class(x, "rwl")
    expect_equal(names(x), "simple_test")
})

test_that("yrs.to.pith counts from 1, as rcs() does", {
    rwl <- data.frame(A = c(1, 1, 1, 1), B = c(2, 2, 2, 2),
                      row.names = 2001:2004)
    d <- data.frame(series = c("A", "B"), d2pith = c(0, 6))
    po <- yrs.to.pith(rwl, d, n.rings = 2)
    expect_equal(po$pith.offset, c(1L, 4L))      # pith present; 3 rings + 1
    expect_type(po$pith.offset, "integer")
    expect_warning(po <- yrs.to.pith(rwl, d[1, ]), "B")
    expect_true(is.na(po$pith.offset[2]))
})

test_that("read.pos info feeds yrs.to.pith and then rcs", {
    p <- quiet(read.pos(pos.dir))
    po <- quiet(yrs.to.pith(p$rwl, p$info))
    expect_equal(po$series, names(p$rwl))
    ok <- po$series[!is.na(po$pith.offset)]
    expect_true(all(po$pith.offset[!is.na(po$pith.offset)] >= 1L))
    r <- rcs(p$rwl[ok], po[po$series %in% ok, c("series", "pith.offset")],
             biweight = TRUE)
    expect_equal(dim(r), dim(p$rwl[ok]))
})
