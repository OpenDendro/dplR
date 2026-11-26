## Simulates a tree-ring collection with a known answer: trees cored in one
## year (some may be dead), two cores each by default, with sample depth
## falling back in time. $truth holds each simulated component.
##
## The terms follow Cook's linear aggregate model, R = A + C + dD1 + dD2 + E
## (Cook 1990, in Cook and Kairiukstis, p. 98-104). Cook notes ring widths
## are multiplicative and that logs make the model linear (p. 98), so the
## terms are added on the log scale:
##   log(width) = log(A) + C + T + E + D1 + D2
## or, with spread.b < 1, on a power scale (Cook and Peters 1997). See
## ?sim.collection and vignette("sim-collection") for each term.
##
## The draw order matches the simulator in the Learning to Love dplR
## book. Options added later draw last, and only when asked for, so they
## leave the default collection unchanged. Changing the order changes the
## collection a seed gives; say so in NEWS if that is done.

sim.collection <- function(n.tree = 20, n.core = 2, end.year = 2025,
                           age.range = c(120, 380),
                           rbar.bt = 0.4, rbar.wt = 0.6, sd.hf = 0.25,
                           phi = 0.5, climate = NULL, climate.phi = 0.3,
                           climate.slow = NULL,
                           sens.sdlog = 0, noise.df = Inf,
                           bai = 600, bai.sdlog = 0.4, juv = 25,
                           bai.trend = 0, bai.age = 0,
                           compete = 0.3, compete.frac = 0.5,
                           compete.phi = 0.97,
                           pith.miss = 5, dead = NULL,
                           release = list(tree = 10, year = 1950,
                                          size = log(2), decay = 25),
                           event = list(year = 1880, frac = 0.5,
                                        size = -log(2), decay = 8),
                           errors = data.frame(series = paste0(site, "03A"),
                                               year = 1800,
                                               type = "missing"),
                           spread.b = 1, spread.b.sd = 0,
                           site = "SIM", digits = 3, seed = NULL) {

    ## ── checks, before any random draws ──
    one.num <- function(x) {
        is.numeric(x) && length(x) == 1 && !is.na(x)
    }
    check <- function(ok, ...) {
        if (!isTRUE(ok)) {
            stop(..., call. = FALSE)
        }
    }
    check(one.num(n.tree) && n.tree >= 2 && n.tree == round(n.tree),
          "'n.tree' must be a whole number, 2 or more")
    check(one.num(n.core) && n.core >= 1 && n.core <= 26 &&
          n.core == round(n.core),
          "'n.core' must be a whole number from 1 to 26 ",
          "(cores are lettered A to Z)")
    check(one.num(end.year) && end.year == round(end.year),
          "'end.year' must be a single year")
    check(is.numeric(age.range) && length(age.range) == 2 &&
          !anyNA(age.range) && age.range[1] >= 1 &&
          age.range[2] >= age.range[1],
          "'age.range' must be two ages, youngest then oldest, ",
          "each at least 1")
    check(one.num(rbar.bt) && one.num(rbar.wt) && rbar.bt >= 0 &&
          rbar.wt >= rbar.bt && rbar.wt < 1,
          "'rbar.bt' and 'rbar.wt' must satisfy ",
          "0 <= rbar.bt <= rbar.wt < 1: ",
          "two cores of one tree agree at least as well as two trees")
    check(one.num(sd.hf) && sd.hf > 0, "'sd.hf' must be above 0")
    check(one.num(phi) && abs(phi) < 1,
          "'phi' must be between -1 and 1; at 1 or beyond the tree's ",
          "memory never fades and the series has no fixed variance")
    check(one.num(climate.phi) && abs(climate.phi) < 1,
          "'climate.phi' must be between -1 and 1")
    check(one.num(sens.sdlog) && sens.sdlog >= 0,
          "'sens.sdlog' must be 0 or more")
    check(one.num(noise.df) && noise.df > 2,
          "'noise.df' must be above 2 (Inf for Gaussian noise); ",
          "at 2 or below a t distribution has no finite variance")
    check(one.num(bai) && bai > 0, "'bai' must be above 0")
    check(one.num(bai.sdlog) && bai.sdlog >= 0,
          "'bai.sdlog' must be 0 or more")
    check(one.num(juv) && juv > 0, "'juv' must be above 0")
    check(one.num(bai.trend) && bai.trend >= 0,
          "'bai.trend' must be 0 or more")
    check(one.num(bai.age) && abs(bai.age) <= 1,
          "'bai.age' is a correlation and must be from -1 to 1")
    check(one.num(compete) && compete >= 0, "'compete' must be 0 or more")
    check(one.num(compete.frac) && compete.frac >= 0 && compete.frac <= 1,
          "'compete.frac' must be from 0 to 1")
    check(one.num(compete.phi) && abs(compete.phi) < 1,
          "'compete.phi' must be between -1 and 1")
    check(one.num(pith.miss) && pith.miss >= 0,
          "'pith.miss' must be 0 or more")
    check(one.num(spread.b) && spread.b > 0 && spread.b <= 1,
          "'spread.b' must be above 0 and at most 1 (1 adds the terms ",
          "on the log scale)")
    check(one.num(spread.b.sd) && spread.b.sd >= 0,
          "'spread.b.sd' must be 0 or more")
    check(is.character(site) && length(site) == 1 && !is.na(site),
          "'site' must be a single character string")
    check(one.num(digits) && digits >= 0 && digits == round(digits),
          "'digits' must be a whole number, 0 or more")
    check(is.null(seed) || one.num(seed), "'seed' must be NULL or a number")
    if (!is.null(dead)) {
        check(is.list(dead) && one.num(dead$frac) && one.num(dead$span) &&
              dead$frac >= 0 && dead$frac <= 1 && dead$span >= 1,
              "'dead' must be NULL or a list with 'frac' (0 to 1) and ",
              "'span' (1 year or more)")
    }
    if (!is.null(release)) {
        check(is.list(release) &&
              all(c("tree", "year", "size", "decay") %in% names(release)),
              "'release' must be NULL or a list with 'tree', 'year', ",
              "'size' and 'decay'")
        check(one.num(release$tree) && release$tree >= 1 &&
              release$tree <= n.tree && release$tree == round(release$tree),
              "'release$tree' is ", format(release$tree),
              " but the collection has trees 1 to ", n.tree,
              "; set 'release = NULL' for no release")
        check(one.num(release$decay) && release$decay > 0,
              "'release$decay' must be above 0")
    }
    if (!is.null(event)) {
        check(is.list(event) &&
              all(c("year", "frac", "size", "decay") %in% names(event)),
              "'event' must be NULL or a list with 'year', 'frac', ",
              "'size' and 'decay'")
        check(one.num(event$frac) && event$frac >= 0 && event$frac <= 1,
              "'event$frac' must be from 0 to 1")
        check(one.num(event$decay) && event$decay > 0,
              "'event$decay' must be above 0")
        ramp <- if (is.null(event$ramp)) 0 else event$ramp
        check(one.num(ramp) && ramp >= 0,
              "'event$ramp' must be a single number of years, 0 or more")
    }
    if (!is.null(errors)) {
        check(is.data.frame(errors) &&
              all(c("series", "year", "type") %in% names(errors)),
              "'errors' must be NULL or a data frame with columns ",
              "'series', 'year' and 'type'")
        if (nrow(errors) > 0) {
            check(all(errors$type %in% c("missing", "false")),
                  "'errors$type' must be \"missing\" or \"false\"")
        }
    }

    if (!is.null(seed)) set.seed(seed)

    ## ── who is in the collection ──
    ## Tree 1 is the oldest. Ages are spaced on a square so old trees are
    ## few, as in most collections.
    k <- (n.tree - seq_len(n.tree)) / (n.tree - 1)
    tree.age <- round(age.range[1] + diff(age.range) * k^2)
    tree.id <- sprintf("%s%02d", site, seq_len(n.tree))
    ids <- expand.grid(core = seq_len(n.core), tree = seq_len(n.tree))[, 2:1]
    series <- paste0(tree.id[ids$tree], LETTERS[ids$core])
    if (!is.null(errors) && nrow(errors) > 0) {
        bad <- setdiff(errors$series, series)
        check(length(bad) == 0,
              "'errors' names ", paste(bad, collapse = ", "),
              ", not a series in this collection (", series[1], " to ",
              series[length(series)], "); set 'errors = NULL' for none")
    }
    ## the outer ring: end.year for a living tree, earlier for a dead one
    outer <- rep(end.year, n.tree)
    if (!is.null(dead)) {
        ## the release tree and trees with planted dating errors stay alive,
        ## because their years are given for a tree cored in end.year
        keep <- integer(0)
        if (!is.null(release)) keep <- release$tree
        if (!is.null(errors) && nrow(errors) > 0) {
            keep <- c(keep,
                      match(substr(errors$series, 1,
                                   nchar(errors$series) - 1),
                            tree.id))
        }
        can.die <- setdiff(seq_len(n.tree), keep)
        n.dead <- min(round(dead$frac * n.tree), length(can.die))
        if (n.dead > 0) {
            who <- sort(can.die[sample.int(length(can.die), n.dead)])
            outer[who] <- end.year - sample.int(dead$span, n.dead,
                                                replace = TRUE)
        }
    }
    pith <- outer - tree.age + 1
    rownames(ids) <- series
    ## A core misses the pith by a few rings, so cores of one tree differ in
    ## length
    first <- pith[ids$tree] + rpois(length(series), pith.miss)
    yrs <- seq(min(pith), end.year)
    n.yr <- length(yrs)

    ## ── C: climate ──
    ## Variance of C + T + E before the tree's memory filter. White input of
    ## variance v comes out of an AR(1) filter with variance v / (1 - phi^2),
    ## so this gives the filtered series a standard deviation of sd.hf (the
    ## scaling of Bunn et al. 2013, Appendix A). A red climate (climate.phi)
    ## goes through two filters, its own and the tree's, and comes out with g
    ## times the variance a white one would. So all three parts are shrunk
    ## by one common factor that brings the filtered total back to sd.hf;
    ## their proportions, and so the prewhitened rbar targets, don't change.
    v <- sd.hf^2 * (1 - phi^2)
    if (is.null(climate) && climate.phi != 0) {
        g <- (1 + phi * climate.phi) /
            ((1 - climate.phi^2) * (1 - phi * climate.phi))
        v <- v / (rbar.bt * g + 1 - rbar.bt)
    }
    sd.c <- sqrt(rbar.bt * v)
    sd.t <- sqrt((rbar.wt - rbar.bt) * v)
    sd.e <- sqrt((1 - rbar.wt) * v)
    if (is.null(climate)) {
        clim <- rnorm(n.yr)
    } else {
        ## a series named by year, rescaled; its shape is kept
        if (!is.numeric(climate) || is.null(names(climate))) {
            stop("'climate' must be a numeric series named by year",
                 call. = FALSE)
        }
        clim <- climate[as.character(yrs)]
        if (anyNA(clim)) {
            stop("'climate' must have a value for every year from ",
                 min(yrs), " to ", end.year, call. = FALSE)
        }
    }
    clim <- (clim - mean(clim)) / sd(clim) * sd.c
    ## red climate: the same shocks, carried forward from year to year
    if (is.null(climate) && climate.phi != 0) {
        clim <- as.numeric(stats::filter(clim, climate.phi,
                                         method = "recursive"))
    }
    ## slow climate, added at the size given (no rescaling, no draws)
    if (is.null(climate.slow)) {
        slow <- rep(0, n.yr)
    } else {
        if (!is.numeric(climate.slow) || is.null(names(climate.slow))) {
            stop("'climate.slow' must be a numeric series named by year",
                 call. = FALSE)
        }
        slow <- as.numeric(climate.slow[as.character(yrs)])
        if (anyNA(slow)) {
            stop("'climate.slow' must have a value for every year from ",
                 min(yrs), " to ", end.year, call. = FALSE)
        }
    }

    ## ── A, T, E and the AR(1) memory ──
    burn <- 50
    ar1 <- function(x) {
        y <- stats::filter(c(rnorm(burn, sd = sd(x)), x), phi,
                           method = "recursive")
        as.numeric(y)[-seq_len(burn)]
    }
    tree.noise <- matrix(rnorm(n.yr * n.tree, sd = sd.t), n.yr, n.tree)
    ## core noise: Gaussian, or t scaled to the same sd. rt() uses the
    ## random numbers differently from rnorm(), so noise.df < Inf changes
    ## every draw after the first core's noise.
    core.noise <- if (is.finite(noise.df)) {
        function(n) rt(n, noise.df) * sqrt((noise.df - 2) / noise.df) * sd.e
    } else {
        function(n) rnorm(n, sd = sd.e)
    }
    ## each tree's growth rate. With bai.age set, part of the log rate comes
    ## from the tree's age in standard units and the rest from the same
    ## draw, so the spread stays at bai.sdlog and no other draw moves.
    z.rate <- rnorm(n.tree)
    z.age <- (tree.age - mean(tree.age)) / sd(tree.age)
    bai.tree <- bai * exp(bai.sdlog * (bai.age * z.age +
                                       sqrt(1 - bai.age^2) * z.rate) -
                          bai.sdlog^2 / 2)
    ## each tree's sensitivity to the climate, drawn only when asked for.
    ## exp(z * s - s^2) has a mean square of 1.
    sens.tree <- if (sens.sdlog > 0) {
        exp(rnorm(n.tree, sd = sens.sdlog) - sens.sdlog^2)
    } else {
        rep(1, n.tree)
    }
    age.mm <- hf <- dist <- matrix(NA_real_, n.yr, length(series),
                                   dimnames = list(yrs, series))
    ## A pulse jumps to size in year y0 and fades by a factor of e every
    ## decay years. With ramp > 0 it builds instead, as 1 - exp(-t / ramp),
    ## and the shape is scaled so its peak is still size; the peak falls at
    ## t = ramp * log(1 + decay / ramp) years after y0.
    pulse <- function(y0, size, decay, ramp = 0) {
        t <- yrs - y0
        if (ramp == 0) return(ifelse(t >= 0, size * exp(-t / decay), 0))
        shape <- function(t) (1 - exp(-t / ramp)) * exp(-t / decay)
        peak <- shape(ramp * log(1 + decay / ramp))
        ifelse(t >= 0, size * shape(t) / peak, 0)
    }
    ## pulses are added to whole columns; years after a dead tree's outer
    ## ring stay NA because dist is NA there
    for (i in seq_along(series)) {
        tr <- ids$tree[i]
        alive <- yrs >= pith[tr] & yrs <= outer[tr]
        hf[alive, i] <- ar1(sens.tree[tr] * clim[alive] +
                            tree.noise[alive, tr] +
                            core.noise(sum(alive))) +
            sens.tree[tr] * slow[alive]
        dist[alive, i] <- 0
    }

    ## ── D1 and D2: disturbance ──
    hit <- integer(0)
    if (!is.null(release)) {
        if (release$year <= pith[release$tree] ||
            release$year > outer[release$tree]) {
            stop("'release$year' is ", release$year, ", but tree ",
                 release$tree, " (", tree.id[release$tree], ") grows from ",
                 pith[release$tree], " to ", outer[release$tree],
                 call. = FALSE)
        }
        cols <- ids$tree == release$tree
        dist[, cols] <- dist[, cols] + pulse(release$year, release$size,
                                             release$decay)
    }
    if (!is.null(event)) {
        ramp <- if (is.null(event$ramp)) 0 else event$ramp
        standing <- which(pith < event$year & outer >= event$year)
        ## Which trees it hits is drawn from a side stream: the
        ## random-number state is put back afterwards, so the draws that
        ## follow are the same with or without an event, and with any frac.
        ## One uniform per tree; the lowest are hit, so a larger frac hits
        ## the same trees plus more.
        old.seed <- get(".Random.seed", envir = .GlobalEnv)
        u <- stats::runif(n.tree)
        assign(".Random.seed", old.seed, envir = .GlobalEnv)
        n.hit <- round(event$frac * length(standing))
        hit <- sort(standing[order(u[standing])][seq_len(n.hit)])
        cols <- ids$tree %in% hit
        dist[, cols] <- dist[, cols] + pulse(event$year, event$size,
                                             event$decay, ramp)
    }

    ## ── competition: A as a stochastic process ──
    ## In a closed canopy, suppression and release by neighbors bend the age
    ## trend into a shape no curve predicts (Cook 1990, p. 100). A slow,
    ## smoothed AR(1) wander on the log scale, shared by the cores of a
    ## tree, does that for a fraction of the trees. It is part of A, so
    ## truth$age includes it.
    n.comp <- round(compete.frac * n.tree)
    comp.trees <- if (compete > 0 && n.comp > 0) {
        sort(sample.int(n.tree, n.comp))
    } else {
        integer(0)
    }
    wander <- matrix(0, n.yr, n.tree)
    for (tr in comp.trees) {
        ## an AR(1) wander, then an 11-year running mean so it changes over
        ## decades rather than from one year to the next
        w <- as.numeric(stats::filter(rnorm(n.yr + 2 * burn), compete.phi,
                                      method = "recursive"))
        w <- as.numeric(stats::filter(w, rep(1 / 11, 11), sides = 2))
        w <- w[burn + seq_len(n.yr)]
        wander[, tr] <- (w - mean(w)) / sd(w) * compete
    }

    ## ── A: geometry, then competition ──
    ## A stem that adds a fixed basal area each year, after a juvenile ramp,
    ## lays down narrower rings as its radius grows (Cook 1990, p. 98).
    ## Each tree's BAI trend is drawn only when asked for.
    bai.beta <- if (bai.trend > 0) {
        rnorm(n.tree, sd = bai.trend)
    } else {
        rep(0, n.tree)
    }
    for (i in seq_along(series)) {
        tr <- ids$tree[i]
        alive <- yrs >= pith[tr] & yrs <= outer[tr]
        age <- yrs[alive] - pith[tr] + 1
        area <- cumsum(bai.tree[tr] * (1 - exp(-age / juv)) *
                       exp(bai.beta[tr] * age / 100))
        radius <- sqrt(area / pi)
        age.mm[alive, i] <- diff(c(0, radius))
    }
    age.mm <- age.mm * exp(wander[, ids$tree])

    ## ── widths, cut to what each core reaches ──
    ## spread.b = 1: multiplicative, spread about A proportional to A.
    ## spread.b < 1: the terms add on a power scale (Box-Cox, p = 1 - b), so
    ## the spread grows as A^b (Cook and Peters 1997). w0 is where the two
    ## agree: a ring at the collection's typical width w0 swings by the same
    ## log amount as with spread.b = 1, wider ones by less, narrower by
    ## more. spread.b.sd > 0 draws a b for each tree, N(spread.b,
    ## spread.b.sd) kept within [0.05, 1]; drawn only when asked for.
    spread.w0 <- NA_real_
    spread.zero <- 0L
    b.tree <- if (spread.b.sd > 0) {
        pmin(pmax(rnorm(n.tree, spread.b, spread.b.sd), 0.05), 1)
    } else {
        rep(spread.b, n.tree)
    }
    if (all(b.tree == 1)) {
        width <- age.mm * exp(hf + dist)
    } else {
        spread.w0 <- exp(mean(log(age.mm), na.rm = TRUE))
        width <- age.mm
        for (i in seq_along(series)) {
            p <- 1 - b.tree[ids$tree[i]]
            z <- hf[, i] + dist[, i]
            if (p == 0) {
                width[, i] <- age.mm[, i] * exp(z)
            } else {
                inner <- (age.mm[, i] / spread.w0)^p + p * z
                ## below zero on the power scale there is no ring: an
                ## absent ring
                spread.zero <- spread.zero + sum(inner <= 0, na.rm = TRUE)
                width[, i] <- spread.w0 * pmax(inner, 0)^(1 / p)
            }
        }
    }
    for (i in seq_along(series)) {
        width[yrs < first[i], i] <- NA
        age.mm[yrs < first[i], i] <- NA
        hf[yrs < first[i], i] <- NA
        dist[yrs < first[i], i] <- NA
    }
    width <- round(width, digits)
    if (any(width == 0, na.rm = TRUE)) {
        warning(sum(width == 0, na.rm = TRUE), " rings round to zero at ",
                digits, " decimals and will read as absent rings",
                call. = FALSE)
    }
    to.rwl <- function(m) {
        out <- as.data.frame(m)
        rownames(out) <- yrs
        class(out) <- c("rwl", "data.frame")
        out
    }
    rwl.true <- to.rwl(width)

    ## ── dating errors ──
    ## Counted in from the bark. A missing ring makes every ring before it
    ## one year too late; a false ring (one ring split in two) makes them
    ## one year too early. Each error is given by its true calendar year,
    ## and errors in one series go in oldest first so a later one is not
    ## moved by an earlier one.
    measured <- width
    if (!is.null(errors) && nrow(errors) > 0) {
        errors <- errors[order(errors$series, errors$year), , drop = FALSE]
        pad <- 5
        measured <- rbind(matrix(NA_real_, pad, ncol(width),
                                 dimnames = list(min(yrs) - pad:1, series)),
                          measured)
        for (j in seq_len(nrow(errors))) {
            s <- errors$series[j]
            y <- errors$year[j]
            x <- measured[, s]
            ok <- !is.na(x)
            yy <- as.numeric(names(x))[ok]
            if (y <= min(yy) || y >= max(yy)) {
                stop(s, " runs ", min(yy), " to ", max(yy),
                     ", so it can't take a dating error at ", y,
                     " (errors go strictly inside a series)", call. = FALSE)
            }
            v.in <- x[ok]
            at <- which(yy == y)
            v.out <- switch(errors$type[j],
                            missing = v.in[-at],
                            false = append(v.in[-at], v.in[at] * c(0.4, 0.6),
                                           after = at - 1))
            ## the outer ring stays in its year; the rings inside it move
            last <- max(which(ok))
            x[] <- NA
            x[seq(last - length(v.out) + 1, last)] <- v.out
            measured[, s] <- x
        }
    }
    ## The measured collection starts at the first measured ring. The years
    ## between the oldest pith and that ring have no rings, and an rwl
    ## object with empty years makes some dplR functions stop. The
    ## truth tables keep them, so match the two by year.
    measured <- measured[rowSums(!is.na(measured)) > 0, , drop = FALSE]
    yrs.m <- as.numeric(rownames(measured))
    rwl <- as.data.frame(measured)
    rownames(rwl) <- yrs.m
    class(rwl) <- c("rwl", "data.frame")

    out <- list(rwl = rwl,
                ids = ids,
                truth = list(
                    rwl = rwl.true,
                    climate = data.frame(year = yrs, climate = clim,
                                         slow = slow),
                    age = to.rwl(age.mm),
                    memory.noise = to.rwl(hf),
                    disturbance = to.rwl(dist),
                    release = release,
                    event = c(event, list(trees = hit)),
                    errors = errors,
                    pith = data.frame(tree = tree.id, pith = pith,
                                      outer = outer, row.names = NULL),
                    competition = tree.id[comp.trees],
                    sensitivity = data.frame(tree = tree.id,
                                             sensitivity = sens.tree,
                                             row.names = NULL),
                    growth = data.frame(tree = tree.id, bai = bai.tree,
                                        bai.trend = bai.beta,
                                        row.names = NULL),
                    params = list(n.tree = n.tree, n.core = n.core,
                                  end.year = end.year,
                                  rbar.bt = rbar.bt, rbar.wt = rbar.wt,
                                  sd.hf = sd.hf,
                                  phi = phi, climate.phi = climate.phi,
                                  sens.sdlog = sens.sdlog,
                                  noise.df = noise.df,
                                  bai = bai, juv = juv,
                                  bai.trend = bai.trend, bai.age = bai.age,
                                  dead = dead,
                                  compete = compete,
                                  compete.frac = compete.frac,
                                  compete.phi = compete.phi,
                                  spread.b = spread.b,
                                  spread.b.sd = spread.b.sd,
                                  spread.b.tree = setNames(b.tree, tree.id),
                                  spread.w0 = spread.w0,
                                  spread.zero = spread.zero, seed = seed)))
    class(out) <- "sim.collection"
    out
}

print.sim.collection <- function(x, ...) {
    rwl <- x$rwl
    tr <- x$truth
    yrs <- as.numeric(rownames(rwl))
    n.tree <- nrow(tr$pith)
    n.dead <- sum(tr$pith$outer < max(tr$pith$outer))
    cat("Simulated collection: ", ncol(rwl), " series from ", n.tree,
        " trees", if (n.dead > 0) paste0(" (", n.dead, " dead)"),
        ", ", min(yrs), " to ", max(yrs), "\n", sep = "")
    cat("Planted (see $truth):\n")
    if (is.null(tr$release)) {
        cat("  release: none\n")
    } else {
        cat("  release: tree ", tr$pith$tree[tr$release$tree], " in ",
            tr$release$year, ", size ", format(tr$release$size, digits = 3),
            " (log scale)\n", sep = "")
    }
    if (is.null(tr$event$year)) {
        cat("  event:   none\n")
    } else {
        cat("  event:   ", tr$event$year, ", ", length(tr$event$trees),
            " trees hit, size ", format(tr$event$size, digits = 3),
            " (log scale)\n", sep = "")
    }
    if (is.null(tr$errors) || nrow(tr$errors) == 0) {
        cat("  dating errors: none\n")
    } else {
        cat("  dating errors: ",
            paste0(tr$errors$series, " ", tr$errors$type, " ",
                   tr$errors$year, collapse = "; "), "\n", sep = "")
    }
    cat("  competition: ", length(tr$competition), " trees\n", sep = "")
    invisible(x)
}
