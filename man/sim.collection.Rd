\encoding{UTF-8}
\name{sim.collection}
\alias{sim.collection}
\alias{print.sim.collection}
\title{Simulate a Tree-Ring Collection}
\description{
  Simulates ring widths for a collection of cored trees from Cook's
  linear aggregate model, with an age trend, a shared climate, noise,
  disturbance and dating errors, and returns the measured widths with
  each simulated component.  Because the answer is known, the
  collection can be used to test detrending, chronology building,
  crossdating and other methods.
}
\usage{
sim.collection(n.tree = 20, n.core = 2, end.year = 2025,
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
                                   year = 1800, type = "missing"),
               spread.b = 1, spread.b.sd = 0,
               site = "SIM", digits = 3, seed = NULL)

\method{print}{sim.collection}(x, \dots)
}
\arguments{
  \item{n.tree}{number of trees, 2 or more.}
  \item{n.core}{cores per tree, 1 to 26. Cores are lettered A, B, \dots}
  \item{end.year}{the year the living trees were cored.}
  \item{age.range}{ages of the youngest and oldest trees. Ages in
    between are spaced on a square, so old trees are few.}
  \item{rbar.bt}{target correlation between trees of the year-to-year
    part of the series (climate, tree and core noise after the tree's
    memory). It sets the share of that variance due to climate.}
  \item{rbar.wt}{target correlation between cores of one tree, at least
    \code{rbar.bt}. The difference \code{rbar.wt - rbar.bt} is the share
    due to noise shared by the cores of a tree.}
  \item{sd.hf}{standard deviation, on the log scale, of the
    year-to-year part after the tree's memory.}
  \item{phi}{AR(1) coefficient of the tree's memory of last year,
    between -1 and 1.}
  \item{climate}{\code{NULL} or a numeric climate series named by year,
    with a value for every year the collection covers. It is rescaled to
    the size \code{rbar.bt} and \code{sd.hf} call for, keeping its
    shape. \code{NULL} draws one.}
  \item{climate.phi}{AR(1) coefficient of a drawn climate. Ignored when
    \code{climate} is given. 0 gives white climate.}
  \item{climate.slow}{\code{NULL} or a numeric series named by year,
    on the log scale, added to the climate at exactly the size given
    (see Details). Use it for a trend or a wave at periods longer than
    those the year-to-year part covers.}
  \item{sens.sdlog}{spread, on the log scale, of each tree's
    sensitivity to the climate. 0 gives every tree the same
    sensitivity.}
  \item{noise.df}{degrees of freedom of a t distribution for the core
    noise, above 2. \code{Inf} gives Gaussian noise; values near 6 give
    the heavier tails seen in real cores.}
  \item{bai}{mean basal area increment, in square units of the widths
    (mm\eqn{^2}{^2} by default), that sets the age trend.}
  \item{bai.sdlog}{spread, on the log scale, of the trees' growth rates.}
  \item{juv}{years of the juvenile ramp in basal area increment.}
  \item{bai.trend}{standard deviation of each tree's change in basal
    area increment with age (per 100 years, log scale). 0 gives every
    tree the same shape of age trend.}
  \item{bai.age}{correlation, from -1 to 1, between a tree's log growth
    rate and its age. Negative values make old trees slow growers, as in
    the modern-sample bias of Briffa and Melvin (2011).}
  \item{compete}{size, on the log scale, of a slow wander in the age
    trend from competition. 0 turns it off.}
  \item{compete.frac}{fraction of trees with the competition wander.}
  \item{compete.phi}{AR(1) coefficient of the competition wander before
    it is smoothed with an 11-year running mean.}
  \item{pith.miss}{mean number of rings, Poisson, by which a core misses
    the pith.}
  \item{dead}{\code{NULL} or a list with \code{frac}, the share of trees
    that died before \code{end.year}, and \code{span}, the number of
    years before \code{end.year} in which their deaths fall. A dead tree
    keeps its age, so the collection reaches further back.}
  \item{release}{\code{NULL} or a list with \code{tree} (a tree number),
    \code{year}, \code{size} (log scale) and \code{decay} (years): an
    endogenous disturbance in one tree.}
  \item{event}{\code{NULL} or a list with \code{year}, \code{frac} (the
    share of trees standing that year that it hits), \code{size} (log
    scale) and \code{decay} (years), and optionally \code{ramp} (years
    to build, default 0): an exogenous disturbance across the site.}
  \item{errors}{\code{NULL} or a data frame with columns \code{series},
    \code{year} (the true calendar year) and \code{type}
    (\code{"missing"} or \code{"false"}): dating errors planted in the
    measured series.}
  \item{spread.b}{slope of log spread on log level, above 0 and at
    most 1 (Cook and Peters 1997). 1 adds the terms on the log scale;
    below 1 adds them on a power scale.}
  \item{spread.b.sd}{spread of each tree's \code{spread.b} around the
    value given. 0 gives every tree the same.}
  \item{site}{prefix for tree and series names.}
  \item{digits}{decimal places the widths are rounded to. The default, 3,
    is 0.001 mm.}
  \item{seed}{\code{NULL} or a number passed to \code{\link{set.seed}}.}
  \item{x}{an object of class \code{"sim.collection"}.}
  \item{\dots}{not used.}
}
\details{
  Each ring is built from the terms of Cook's (1990) linear aggregate
  model.  Ring widths are multiplicative, so the terms add on the log
  scale:

  \deqn{\log(w) = \log(A) + C + T + E + D1 + D2}{log(w) = log(A) + C + T + E + D1 + D2}

  \describe{
    \item{A}{the age trend: the ring a stem lays down if it adds a fixed
      basal area each year after a juvenile ramp, so widths fall as the
      radius grows (Cook 1990, p. 98).  With \code{compete > 0} a share
      of the trees also gets a slow, smoothed wander on the log scale, a
      competition history no detrending curve assumes (Cook 1990,
      p. 100).  \code{bai.trend} and \code{bai.age} vary the shape and
      rate of the trend among trees.}
    \item{C}{climate, shared by every tree and felt through each tree's
      sensitivity (\code{sens.sdlog}).}
    \item{T}{noise shared by the cores of one tree.}
    \item{E}{noise in each core, Gaussian or t (\code{noise.df}).}
    \item{D1}{an endogenous disturbance, a release in one tree
      (\code{release}).}
    \item{D2}{an exogenous disturbance hitting a share of the trees
      (\code{event}).  Cook defines D2 by its synchrony in all trees;
      set \code{frac = 1} for that.}
  }

  \eqn{C + T + E}{C + T + E} pass through an AR(1) filter with
  coefficient \code{phi}, the tree's memory (Cook 1990, p. 130--131).
  Their variances are set so that the filtered sum has standard
  deviation \code{sd.hf} and the filtered parts give the target
  correlations, \code{rbar.bt = var(C) / total} and
  \code{rbar.wt = (var(C) + var(T)) / total}, using the scaling of Bunn
  et al. (2013, Appendix A).  A red climate (\code{climate.phi}) is
  allowed for in that scaling.  \code{D1}, \code{D2} and
  \code{climate.slow} are added after the filter as fixed shapes, so
  \code{climate.slow} comes out at exactly the size given and leaves
  \code{rbar.bt}, \code{rbar.wt} and \code{sd.hf} describing the
  year-to-year part alone.  With \code{sens.sdlog > 0}, trees that
  differ in sensitivity agree less, and the correlation between trees
  falls below \code{rbar.bt}.

  With \code{spread.b < 1} the terms add on a power scale,
  \eqn{p = 1 - b}{p = 1 - b}, in Box-Cox form,
  \eqn{(A/w_0)^p + p(C + T + E + D1 + D2)}{(A/w0)^p + p * (C + T + E + D1 + D2)},
  so the spread of widths grows as \eqn{A^b}{A^b} (Cook and Peters
  1997).  \eqn{w_0}{w0} is the geometric mean of A over the collection,
  where both forms give the same swing.  A value below zero on the power
  scale becomes an absent ring.

  Dating errors are planted last, in the measured series only, counted
  in from the bark.  A missing ring makes every ring before it one year
  too late; a false ring (one ring split 40:60) makes them one year too
  early.  Trees with planted errors and the release tree are kept alive
  when \code{dead} is used.

  The default collection plants a release in tree 10 in 1950, an event
  in 1880 that hits half the trees, and a missing ring in 1800 in core
  \code{"SIM03A"}.  Set \code{release}, \code{event} and \code{errors}
  to \code{NULL} for a collection with none.  When \code{n.tree} is
  small, set these to trees and years that exist.

  A given \code{seed} gives the same collection within a version of
  \pkg{dplR}.  Later versions may change the draws.  Options
  that are off by default draw only when turned on, after the others, so
  turning on \code{sens.sdlog}, \code{bai.trend}, \code{spread.b.sd} or
  \code{event} leaves the other draws for a seed unchanged.
  \code{noise.df}, \code{dead} and \code{climate} change the draws that
  follow them.  Giving \code{seed} calls \code{\link{set.seed}}, which
  resets the random-number stream of the session.  The trees hit by
  \code{event} are drawn from a side stream: \code{.Random.seed} is saved
  and put back around that draw.
}
\value{
  An object of class \code{"sim.collection"}, a list with
  \item{rwl}{the measured widths, an object of class \code{"rwl"}, with
    the dating errors in place, from the first measured ring to
    \code{end.year}.  The tables in \code{truth} start earlier, at the
    oldest pith, so match the two by year (row names).}
  \item{ids}{a data frame of tree and core numbers for each series, as
    \code{\link{read.ids}} gives, for use with \code{\link{treeMean}}
    and \code{\link{rwi.stats}}.}
  \item{truth}{a list of the simulated components and settings:
    \code{rwl}, the widths without dating errors;
    \code{climate}, a data frame of year, the climate C and the slow
    part;
    \code{age}, the age trend A for each core (including competition),
    as \code{"rwl"};
    \code{memory.noise}, \eqn{C + T + E}{C + T + E} after the tree's
    memory, plus the slow part, on the log scale, as \code{"rwl"};
    \code{disturbance}, \eqn{D1 + D2}{D1 + D2} on the log scale, as
    \code{"rwl"};
    \code{release}; \code{event}, with \code{trees}, the tree numbers it
    hit; \code{errors};
    \code{pith}, a data frame of each tree's pith and outer-ring years;
    \code{competition}, the trees with the competition wander;
    \code{sensitivity} and \code{growth}, per-tree draws;
    and \code{params}, the arguments and derived values such as each
    tree's \code{spread.b}.}
}
\references{
  Briffa, K. R. and Melvin, T. M. (2011) A closer look at Regional Curve
  Standardization of tree-ring records: justification of the need, a
  warning of some pitfalls, and suggested improvements in its
  application.  In Hughes, M. K., Swetnam, T. W., and Diaz, H. F.,
  editors, \emph{Dendroclimatology: Progress and Prospects}, Springer,
  113\enc{–}{--}145.

  Bunn, A. G., Jansma, E., Korpela, M., Westfall, R. D., and Baldwin,
  J. (2013) Using simulations and data to evaluate mean sensitivity
  (\eqn{\zeta}{zeta}) as a useful statistic in dendrochronology.
  \emph{Dendrochronologia}, \bold{31}(3), 250\enc{–}{--}254.

  Cook, E. R. (1990) A conceptual linear aggregate model for tree
  rings.  In Cook, E. R. and Kairiukstis, L. A., editors, \emph{Methods
  of Dendrochronology: Applications in the Environmental Sciences},
  Springer, 98\enc{–}{--}104.

  Cook, E. R. and Peters, K. (1997) Calculating unbiased tree-ring
  indices for the study of climatic and environmental change.
  \emph{The Holocene}, \bold{7}(3), 361\enc{–}{--}370.
}
\author{ Andy Bunn. }
\seealso{ \code{\link{detrend}}, \code{\link{chron}},
  \code{\link{rwi.stats}}, \code{\link{xdate.report}} }
\examples{
sim <- sim.collection(seed = 1)
sim
rwl.stats(sim$rwl)[1:5, ]

## the true age trend against a fitted one for one core
s <- "SIM05A"
fit <- detrend.series(sim$rwl[[s]], method = "ModNegExp",
                      make.plot = FALSE, return.info = TRUE)
## the true parts start at the oldest pith, so match by year
true.age <- sim$truth$age[rownames(sim$rwl), s]
cor(fit$curves, true.age, use = "complete.obs")

## a clean collection: no release, no event, no dating errors
clean <- sim.collection(release = NULL, event = NULL, errors = NULL,
                        seed = 1)
}
\keyword{ datagen }
