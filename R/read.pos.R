## read.pos(): read CooRecorder (.pos) coordinate files.
##
## AGB Nov 2026. Ported from Kevin Anchukaitis's read_pos() in dplPy
## (src/dplpy/read_pos.py, Oct 2026), which was itself modeled on read_pos() in
## Colin Maher's modendro package (MIT). A .pos file stores the x,y position
## (mm) of each ring boundary along a measured path, written from the bark
## inward. A ring width is the length of the path between two boundaries, so
## the widths come out at full precision rather than rounded to the 0.01 or
## 0.001 mm of a CDendro .rwl export, and the file's other contents --
## seasonwood boundaries, the pith position, comments -- are kept.
##
## Where this departs from the dplPy version, and why:
##
##   * Coordinates must be marked as millimeters. dplPy parsed the "All
##     coordinates in millimeters" header line and then never used it, so a
##     file without it would be read with its widths in whatever unit the
##     coordinates are in. I could not find out what that unit is for an
##     unmarked file, so such a file is not read and says why. A SCALE other
##     than 1 is refused for the same reason.
##   * The version check uses numeric_version(). dplPy packed "7.8.1" into the
##     integer 781, which would turn "10.0" into 100 and refuse it as older
##     than 7.8.
##   * A line in the coordinate block that does not parse stops that file.
##     dplPy skipped it. A skipped boundary merges two rings and moves the date
##     of every ring inside it by a year, with nothing to show it happened.
##   * Undated files are kept apart. A file with no DATED line gets relative
##     years (outer ring 0), which is what a floating series needs, but stacked
##     into one rwl with dated series those years would sit on the calendar
##     axis as if they meant something. They go in $floating instead.
##   * Earlywood and latewood are split by position in the ring: segments
##     outside the seasonwood (W) point are latewood, inside it earlywood. In
##     dplPy a kept segment ending on a crack (gap) point in a ring with a W
##     point was counted in the whole ring but in neither part. Here ew + lw
##     equals the ring wherever both are given. A ring with more than one W
##     point gets NA for both, with a warning naming the years. modendro
##     (checked Nov 2026) counts every point in a ring, so a crack's two gap
##     points trip its test; it then sets ew and lw to NA for the whole
##     series, and the message it builds is never issued. In complex_test
##     that loses all 173 years over the cracks in 1861 and 1883.
##   * W and gap points after the innermost boundary are all dropped, with a
##     warning. modendro trims at most two and dplPy one. erroneous_order
##     ends with 63 W points saved out of order; kept, they made a 147 mm
##     "ring" inside the innermost boundary in modendro and moved its
##     distance to pith.
##   * The pith offset from yrs.to.pith() follows dplR's convention (1 = pith
##     present), where dplPy's is 0.
##
## Kept from dplPy and modendro: a crack is measured around, not through (the
## segment into the first gap point is kept, segments between gap points are
## dropped, and after a lone gap point the segment leaving it is dropped); the
## jump between the two points of a multipoint line is not growth; #ZEROn
## repeats a point n times, giving n zero-width rings; CooRecorder 7.8 is
## required, the first version to record the pith position.

read.pos <- function(path) {
    if (!is.character(path) || length(path) == 0L || anyNA(path))
        stop("'path' must be a character vector of .pos files or directories")
    files <- pos.gather(path)
    if (length(files) == 0L)
        stop("no .pos files found in ", paste(sQuote(path), collapse = ", "))

    stems <- sub("\\.pos$", "", basename(files), ignore.case = TRUE)
    names.out <- make.unique(stems, sep = "_")
    renamed <- names.out != stems
    if (any(renamed))
        warning("duplicate series names (file names) renamed: ",
                paste0(sQuote(files[renamed]), " -> ", names.out[renamed],
                       collapse = "; "), call. = FALSE)

    res <- vector("list", length(files))
    not.read <- data.frame(file = character(0), reason = character(0),
                           stringsAsFactors = FALSE)
    for (i in seq_along(files)) {
        r <- tryCatch(pos.parse(files[i], names.out[i]),
                      error = function(e) conditionMessage(e))
        if (is.character(r)) {
            not.read <- rbind(not.read,
                              data.frame(file = files[i], reason = r,
                                         stringsAsFactors = FALSE))
        } else {
            res[[i]] <- r
        }
    }
    res <- res[!vapply(res, is.null, FALSE)]

    if (length(res) == 0L)
        stop("no .pos file could be read:\n",
             paste0("  ", basename(not.read$file), ": ", not.read$reason,
                    collapse = "\n"), call. = FALSE)
    if (nrow(not.read) > 0L)
        warning(nrow(not.read), " of ", length(files), " .pos ",
                ngettext(length(files), "file was", "files were"),
                " not read and ", ngettext(nrow(not.read), "is", "are"),
                " missing from the result (see $not.read): ",
                paste0(basename(not.read$file), " (", not.read$reason, ")",
                       collapse = "; "), call. = FALSE)

    info <- do.call(rbind, lapply(res, `[[`, "info"))
    row.names(info) <- NULL
    coords <- do.call(rbind, lapply(res, `[[`, "coords"))
    row.names(coords) <- NULL

    dated <- info$dated
    if (any(!dated))
        warning(sum(!dated), " ", ngettext(sum(!dated), "file has", "files have"),
                " no outer date (no DATED line) and ",
                ngettext(sum(!dated), "was", "were"), " given relative years ",
                "(outermost ring = 0) in $floating, not $rwl: ",
                paste(info$series[!dated], collapse = ", "), call. = FALSE)

    pick <- function(what, which)
        pos.as.rwl(setNames(lapply(res[which], `[[`, what),
                            info$series[which]))

    ew <- pick("ew", dated)
    lw <- pick("lw", dated)
    list(rwl = pick("rw", dated),
         ew = ew, lw = lw,
         floating = pick("rw", !dated),
         info = info,
         coords = coords,
         not.read = not.read)
}

## Expand directories (recursively) into their .pos files; pass files through.
pos.gather <- function(path) {
    out <- character(0)
    for (p in path) {
        if (dir.exists(p)) {
            out <- c(out, sort(list.files(p, pattern = "\\.pos$",
                                          ignore.case = TRUE,
                                          recursive = TRUE,
                                          full.names = TRUE)))
        } else if (file.exists(p)) {
            out <- c(out, p)
        } else {
            stop("no such file or directory: ", sQuote(p), call. = FALSE)
        }
    }
    out
}

## Named numeric vectors (names = years) to an rwl object, or NULL if none.
pos.as.rwl <- function(x) {
    x <- x[!vapply(x, is.null, FALSE)]
    x <- x[vapply(x, function(z) any(!is.na(z)), FALSE)]
    if (length(x) == 0L)
        return(NULL)
    yrs <- as.numeric(unlist(lapply(x, names), use.names = FALSE))
    span <- seq(min(yrs), max(yrs))
    out <- as.data.frame(lapply(x, function(z) {
        v <- rep(NA_real_, length(span))
        v[match(as.numeric(names(z)), span)] <- unname(z)
        v
    }), check.names = FALSE)
    row.names(out) <- span
    class(out) <- c("rwl", "data.frame")
    out
}

## The "key=value; key=value;" pairs on the #C lines, keys lower-cased.
pos.header.pairs <- function(clines) {
    parts <- trimws(unlist(strsplit(clines, ";", fixed = TRUE)))
    kv <- regmatches(parts, regexec("^([A-Za-z]+)\\s*=\\s*(.*)$", parts))
    kv <- kv[lengths(kv) == 3L]
    vals <- vapply(kv, `[`, "", 3L)
    names(vals) <- tolower(vapply(kv, `[`, "", 2L))
    vals
}

pos.num <- function(x) {
    if (is.null(x) || is.na(x)) return(NA_real_)
    m <- regmatches(x, regexpr("-?[0-9]+(\\.[0-9]+)?", x))
    if (length(m) == 0L) NA_real_ else as.numeric(m)
}

## Parse one file. Errors (with a short reason) for anything that would make
## the widths wrong; read.pos() collects those into $not.read.
pos.parse <- function(fname, series) {
    lines <- readLines(fname, warn = FALSE)
    lines <- enc.resolve(lines, encoding = NULL, fname = fname)$lines
    if (length(lines) == 0L || !startsWith(lines[1L], "#DENDRO"))
        stop("not a CooRecorder file (line 1 does not start with #DENDRO)")

    trimmed <- trimws(lines)
    is.hash <- startsWith(trimmed, "#")
    clines <- sub("^#C\\s*", "", trimmed[grepl("^#C( |$)", trimmed)])
    pairs <- pos.header.pairs(clines)

    ## version
    ver <- NA_character_
    if (!is.na(pairs["coorecorder"])) {
        v <- regmatches(pairs["coorecorder"],
                        regexpr("^[0-9]+(\\.[0-9]+)*", pairs["coorecorder"]))
        if (length(v) == 1L) ver <- v
    }
    if (!is.na(ver) && numeric_version(ver) < numeric_version("7.8"))
        stop("written by CooRecorder ", ver, ", before 7.8 (no pith position)")

    ## units
    if (!any(grepl("^#All coordinates in millimet", trimmed, ignore.case = TRUE)))
        stop("coordinates are not marked as millimeters, so the unit of the ",
             "widths is unknown")
    sc <- regmatches(trimmed, regexec("^SCALE\\s+(\\S+)", trimmed,
                                      ignore.case = TRUE))
    sc <- sc[lengths(sc) == 2L]
    if (length(sc) > 0L && !isTRUE(as.numeric(sc[[1L]][2L]) == 1))
        stop("SCALE is ", sc[[1L]][2L], ", not 1; the unit of the widths is ",
             "unknown")

    ## outer date
    dl <- regmatches(clines, regexec("^DATED\\s+(-?[0-9]+)", clines,
                                     ignore.case = TRUE))
    dl <- dl[lengths(dl) == 2L]
    dated <- length(dl) > 0L
    od <- if (dated) as.integer(dl[[1L]][2L]) else 0L

    ## free comment: #C lines that are neither DATED nor key=value metadata
    is.meta <- grepl("^DATED\\s", clines, ignore.case = TRUE) |
        grepl("^[A-Za-z]+\\s*=", clines)
    comment <- clines[!is.meta & nzchar(clines)]
    comment <- if (length(comment)) paste(comment, collapse = "; ") else NA_character_

    ## points
    body.idx <- which(!is.hash & nzchar(trimmed) &
                      !grepl("^SCALE( |$)", trimmed, ignore.case = TRUE))
    pts <- vector("list", length(body.idx))
    pair.re <- "-?[0-9]+(\\.[0-9]+)?,-?[0-9]+(\\.[0-9]+)?"
    for (k in seq_along(body.idx)) {
        s <- trimmed[body.idx[k]]
        is.D <- startsWith(s, "D")
        if (is.D) s <- substring(s, 2L)
        rep.n <- 1L
        zm <- regmatches(s, regexec("#ZERO([0-9]*)", s, ignore.case = TRUE))[[1L]]
        if (length(zm) == 2L) {
            if (nzchar(zm[2L])) rep.n <- 1L + as.integer(zm[2L])
            s <- trimws(sub("#ZERO[0-9]*.*$", "", s, ignore.case = TRUE))
        }
        hash <- regexpr("#", s, fixed = TRUE)
        label <- NA_character_
        if (hash > 0L) {
            label <- trimws(substring(s, hash + 1L))
            if (!nzchar(label)) label <- NA_character_
            s <- trimws(substring(s, 1L, hash - 1L))
        }
        toks <- strsplit(s, "\\s+")[[1L]]
        if (length(toks) == 0L || length(toks) > 2L ||
            !all(grepl(paste0("^", pair.re, "$"), toks)) ||
            (is.D && length(toks) != 1L))
            stop("line ", body.idx[k], " is not a coordinate line: ",
                 sQuote(trimmed[body.idx[k]]))
        xy <- matrix(as.numeric(unlist(strsplit(toks, ",", fixed = TRUE))),
                     ncol = 2L, byrow = TRUE)
        if (is.D) {
            lab <- if (is.na(label)) "" else tolower(label)
            type <- if (grepl("gap|%", lab)) "gap" else "W"
        } else if (nrow(xy) == 2L) {
            type <- c("multi1", "multi2")
        } else {
            type <- "reg"
        }
        lab.out <- c(label, rep(NA_character_, length(type) - 1L))
        one <- data.frame(x = xy[, 1L], y = xy[, 2L], type = type,
                          label = lab.out, stringsAsFactors = FALSE)
        pts[[k]] <- one[rep(seq_len(nrow(one)), times = rep.n), , drop = FALSE]
    }
    pts <- do.call(rbind, pts)
    if (is.null(pts))
        stop("no coordinates")
    ## a W or gap point after the last boundary has no ring to belong to
    n.trail <- 0L
    while (nrow(pts) > 0L && pts$type[nrow(pts)] %in% c("W", "gap")) {
        pts <- pts[-nrow(pts), , drop = FALSE]
        n.trail <- n.trail + 1L
    }
    if (n.trail > 0L)
        warning(series, ": ", n.trail, " seasonwood or crack ",
                ngettext(n.trail, "point follows", "points follow"),
                " the innermost ring boundary and ",
                ngettext(n.trail, "was", "were"), " dropped. ",
                ngettext(n.trail, "It belongs", "They belong"),
                " to no ring, which usually means CooRecorder saved the ",
                "points out of order. In the rings they came from, ",
                "earlywood and latewood are missing (W points) and a crack ",
                "is measured through, not around (gap points). Plot $coords ",
                "to check.",
                call. = FALSE)
    row.names(pts) <- NULL
    n <- nrow(pts)
    is.bound <- pts$type %in% c("reg", "multi1")
    if (sum(is.bound) < 2L)
        stop("fewer than two ring boundaries")
    if (!is.bound[1L])
        stop("the first point is not a ring boundary")

    ## length of the segment arriving at each point (none for the first)
    seg <- c(NA_real_, sqrt(diff(pts$x)^2 + diff(pts$y)^2))

    ## cracks: keep the way in, drop the way across and (lone gap) the way out
    r <- rle(pts$type == "gap")
    ends <- cumsum(r$lengths)
    starts <- ends - r$lengths + 1L
    for (g in which(r$values)) {
        i <- starts[g]; j <- ends[g]
        if (j > i) seg[(i + 1L):j] <- NA_real_
        if (j == i && j < n) seg[j + 1L] <- NA_real_
    }
    ## the jump between the two points of a multipoint line is not growth
    seg[pts$type == "multi2"] <- NA_real_

    ## each boundary is the outer edge of the ring inside it; other points
    ## inherit the year of the boundary before them; a segment belongs to the
    ## ring at its outer end
    yr.at <- rep(NA_integer_, n)
    yr.at[is.bound] <- od - seq_len(sum(is.bound)) + 1L
    yr.at <- yr.at[cummax(ifelse(is.na(yr.at), 0L, seq_len(n)))]
    seg.yr <- c(NA_integer_, yr.at[-n])

    keep <- !is.na(seg) & !is.na(seg.yr)
    rw <- tapply(seg[keep], seg.yr[keep], sum)
    rw.years <- seq(od - sum(is.bound) + 2L, od)
    rw <- setNames(as.numeric(rw[as.character(rw.years)]), rw.years)

    ## seasonwood: within a ring, latewood until the W point, earlywood after
    ew <- lw <- NULL
    if (any(pts$type == "W")) {
        passed <- logical(n)
        state <- FALSE
        for (i in seq_len(n)) {
            if (is.bound[i]) state <- FALSE
            if (pts$type[i] == "W") state <- TRUE
            passed[i] <- state
        }
        ## a segment is earlywood if the W point is at or before its outer end
        seg.passed <- c(FALSE, passed[-n])
        nW <- tapply(pts$type == "W", yr.at, sum)
        w.years <- as.integer(names(nW)[nW == 1L])
        multi.W <- as.integer(names(nW)[nW > 1L])
        if (length(multi.W))
            warning(series, ": more than one seasonwood point in ",
                    ngettext(length(multi.W), "year ", "years "),
                    paste(sort(multi.W), collapse = ", "),
                    "; earlywood and latewood set to NA there", call. = FALSE)
        in.w <- keep & seg.yr %in% w.years
        sum.by <- function(sel) {
            out <- setNames(rep(NA_real_, length(rw.years)), rw.years)
            out[as.character(w.years[w.years %in% rw.years])] <- 0
            s <- tapply(seg[sel], seg.yr[sel], sum)
            out[names(s)] <- s
            out
        }
        lw <- sum.by(in.w & !seg.passed)
        ew <- sum.by(in.w & seg.passed)
    }

    ## distance to pith from the innermost point, and the file's own values
    pith <- if (!is.na(pairs["pithcoordinates"]))
        as.numeric(strsplit(pairs["pithcoordinates"], ",", fixed = TRUE)[[1L]])
    else NULL
    d2pith <- if (length(pith) == 2L && !anyNA(pith))
        sqrt((pts$x[n] - pith[1L])^2 + (pts$y[n] - pith[2L])^2)
    else NA_real_

    info <- data.frame(
        series = series,
        file = fname,
        dated = dated,
        first = min(rw.years),
        last = max(rw.years),
        n.rings = length(rw.years),
        d2pith = d2pith,
        d2pith.file = pos.num(pairs["distancetopith"]),
        yrs.to.pith.file = as.integer(pos.num(pairs["yearstopith"])),
        radius = sum(rw, na.rm = TRUE) + if (is.na(d2pith)) 0 else d2pith,
        radius.file = pos.num(pairs["radius"]),
        seasonwood = !is.null(ew),
        comment = comment,
        coo.version = ver,
        stringsAsFactors = FALSE)

    coords <- data.frame(series = series, pts, year = yr.at,
                         stringsAsFactors = FALSE)

    list(rw = rw, ew = ew, lw = lw, info = info, coords = coords)
}

## yrs.to.pith(): estimate a pith offset from a distance to pith.
##
## AGB Nov 2026. Ported from dplPy's yrs_to_pith() (Kevin Anchukaitis), which
## ports modendro's yrs_to_pith() (Colin Maher). The number of unmeasured rings
## is the distance to pith over a mean innermost ring width, rounded. The
## result is a pith offset in dplR's sense, for rcs(): rings from the first
## measured ring to the pith, counting the first, so 1 = pith present and an
## estimate of n unmeasured rings is n + 1. dplPy counts from 0.
yrs.to.pith <- function(rwl, d2pith, method = c("dist", "rings"),
                        n.rings = 10) {
    method <- match.arg(method)
    if (!is.data.frame(rwl))
        stop("'rwl' must be a data.frame of ring widths")
    if (!is.data.frame(d2pith) ||
        !all(c("series", "d2pith") %in% names(d2pith)))
        stop("'d2pith' must be a data.frame with columns 'series' and ",
             "'d2pith' (read.pos()$info has both)")
    if (!is.numeric(n.rings) || length(n.rings) != 1L || n.rings < 1)
        stop("'n.rings' must be a single number of at least 1")
    n.rings <- as.integer(n.rings)

    d.map <- setNames(as.numeric(d2pith$d2pith), as.character(d2pith$series))
    ids <- names(rwl)
    no.d <- setdiff(ids, names(d.map))
    if (length(no.d))
        warning("no distance to pith for ", length(no.d), " ",
                ngettext(length(no.d), "series", "series"), " (pith.offset ",
                "is NA): ", paste(no.d, collapse = ", "), call. = FALSE)

    yrs <- as.numeric(row.names(rwl))
    out <- lapply(ids, function(id) {
        d <- unname(d.map[id])
        x <- rwl[[id]][order(yrs)]
        x <- x[!is.na(x)]                  # innermost first
        if (is.na(d) || length(x) == 0L)
            return(data.frame(series = id, d2pith = d, mean.rw = NA_real_,
                              pith.offset = NA_integer_,
                              stringsAsFactors = FALSE))
        used <- if (method == "rings") {
            head(x, n.rings)
        } else {
            u <- x[cumsum(x) < d]
            if (length(u) < n.rings) head(x, n.rings) else u
        }
        m <- mean(used)
        po <- if (is.finite(m) && m > 0) as.integer(round(d / m)) + 1L
              else NA_integer_
        data.frame(series = id, d2pith = d, mean.rw = m, pith.offset = po,
                   stringsAsFactors = FALSE)
    })
    out <- do.call(rbind, out)
    row.names(out) <- NULL
    out
}
