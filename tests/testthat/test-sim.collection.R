context("function sim.collection")

test_that("sim.collection returns a classed list with rwl parts", {
    sim <- sim.collection(seed = 1)
    expect_s3_class(sim, "sim.collection")
    expect_s3_class(sim$rwl, "rwl")
    expect_s3_class(sim$truth$rwl, "rwl")
    expect_s3_class(sim$truth$age, "rwl")
    expect_equal(ncol(sim$rwl), 40)
    expect_equal(names(sim$rwl), rownames(sim$ids))
    expect_equal(max(as.numeric(rownames(sim$rwl))), 2025)
    expect_true(all(sim$rwl > 0, na.rm = TRUE))
    expect_output(print(sim), "40 series from 20 trees")
})

test_that("a seed fixes the collection, and its draws do not change", {
    a <- sim.collection(seed = 1)
    b <- sim.collection(seed = 1)
    expect_identical(a, b)
    ## Values from the book's simulator (learningToLoveDplR
    ## R/sim-collection.R, md5 13cbe3a6...), at its digits = 2 and at this function's default of 3. A change here
    ## means the draws moved; see the note at the top of R/sim.collection.R.
    expect_equal(a$rwl[as.character(1950:1952), "SIM10A"],
                 c(0.627, 0.846, 0.789))
    a2 <- sim.collection(seed = 1, digits = 2)
    expect_equal(a2$rwl[as.character(1950:1952), "SIM10A"],
                 c(0.63, 0.85, 0.79))
    expect_equal(min(as.numeric(rownames(a$rwl))), 1650)
    expect_equal(a$truth$event$trees, c(1L, 2L, 6L, 9L, 10L, 13L))
})

test_that("options that draw last leave other draws unchanged", {
    a <- sim.collection(seed = 2)
    b <- sim.collection(seed = 2, sens.sdlog = 0.3)
    expect_identical(a$truth$climate, b$truth$climate)
    c2 <- sim.collection(seed = 2, event = NULL)
    expect_identical(a$truth$memory.noise, c2$truth$memory.noise)
    expect_identical(a$truth$age, c2$truth$age)
})

test_that("planted errors shift the measured series", {
    sim <- sim.collection(seed = 1)
    m <- sim$rwl[["SIM03A"]]
    t <- sim$truth$rwl[["SIM03A"]]
    yrs <- as.numeric(rownames(sim$rwl))
    ## after the missing ring in 1800, measured matches truth
    later <- yrs > 1800
    expect_equal(m[later], t[as.numeric(rownames(sim$truth$rwl)) > 1800])
    ## before it, each ring sits one year late
    tt <- setNames(t, rownames(sim$truth$rwl))
    mm <- setNames(m, rownames(sim$rwl))
    expect_equal(unname(mm[as.character(1790:1798)]),
                 unname(tt[as.character(1789:1797)]))
})

test_that("a clean collection has no planted parts", {
    sim <- sim.collection(release = NULL, event = NULL, errors = NULL,
                          seed = 1)
    expect_identical(as.matrix(sim$rwl),
                     as.matrix(sim$truth$rwl[rownames(sim$rwl), ]))
    ## the measured rwl has no empty years
    expect_true(all(rowSums(!is.na(sim$rwl)) > 0))
    expect_true(nrow(sim$truth$rwl) > nrow(sim$rwl))
    expect_true(all(sim$truth$disturbance == 0, na.rm = TRUE))
    expect_output(print(sim), "dating errors: none")
})

test_that("site renames series, and the default error follows it", {
    sim <- sim.collection(site = "ABC", seed = 1)
    expect_true(all(startsWith(names(sim$rwl), "ABC")))
    expect_equal(sim$truth$errors$series, "ABC03A")
})

test_that("bad arguments stop with a message naming them", {
    expect_error(sim.collection(n.tree = 1), "n.tree")
    expect_error(sim.collection(n.tree = 5), "release\\$tree")
    expect_error(sim.collection(n.tree = 5, release = NULL,
                                errors = data.frame(series = "SIM09A",
                                                    year = 1900,
                                                    type = "missing")),
                 "SIM09A")
    expect_error(sim.collection(rbar.bt = 0.7, rbar.wt = 0.5), "rbar")
    expect_error(sim.collection(phi = 1), "phi")
    expect_error(sim.collection(noise.df = 2), "noise.df")
    expect_error(sim.collection(spread.b = 0), "spread.b")
    expect_error(sim.collection(errors = data.frame(series = "SIM03A",
                                                    year = 1800,
                                                    type = "extra")),
                 "missing")
    expect_error(sim.collection(release = list(tree = 10, year = 2100,
                                               size = 1, decay = 5),
                                seed = 1),
                 "release\\$year")
    expect_error(sim.collection(climate = 1:10), "climate")
})
