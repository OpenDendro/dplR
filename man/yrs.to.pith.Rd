\encoding{UTF-8}
\name{yrs.to.pith}
\alias{yrs.to.pith}
\title{ Estimate Pith Offset from Distance to Pith }
\description{
  Estimates the number of rings between the innermost measured ring and the
  pith from a distance to pith and the innermost ring widths, and returns it
  as a pith offset for \code{\link{rcs}}.
}
\usage{
yrs.to.pith(rwl, d2pith, method = c("dist", "rings"), n.rings = 10)
}
\arguments{
  \item{rwl}{ a \code{data.frame} of ring widths with series as columns and
    years as row names, such as the \code{rwl} element of
    \code{\link{read.pos}}. }
  \item{d2pith}{ a \code{data.frame} with columns \code{series} and
    \code{d2pith} (distance from the innermost measured ring to the pith, in
    the units of \code{rwl}). The \code{info} element of
    \code{\link{read.pos}} can be passed as it is. }
  \item{method}{ \code{"dist"} divides the distance by the mean of as many
    innermost rings as fit within it, or of the innermost \code{n.rings} if
    fewer fit. \code{"rings"} divides by the mean of the innermost
    \code{n.rings}. }
  \item{n.rings}{ the number of innermost rings averaged for
    \code{"rings"}, and the least number averaged for \code{"dist"}. }
}
\details{
  The number of unmeasured rings is \code{d2pith} divided by the mean ring
  width, rounded to a whole number. The estimate assumes the unmeasured
  rings grew at about the rate of the innermost measured ones. Rings near
  the pith are often wider, so the estimate tends to run high when the
  innermost measured rings are narrow.

  The pith offset counts from the innermost measured ring, which is 1, as
  \code{\link{rcs}} expects. A series with the pith measured
  (\code{d2pith} of 0) gets 1, and an estimate of \var{n} unmeasured rings
  gets \var{n} + 1. dplPy's \code{yrs_to_pith} returns \var{n}.
}
\value{
  A \code{data.frame} with one row per series in \code{rwl} and columns
  \code{series}, \code{d2pith}, \code{mean.rw} (the mean width used) and
  \code{pith.offset} (\code{integer}). Series with no distance to pith get
  \code{NA} and are named in a warning. \code{\link{rcs}} needs a value for
  every series, so fill or drop these before passing the table on.
}
\author{ Andy Bunn. Ported from \code{yrs_to_pith} in dplPy by Kevin
  Anchukaitis, which ports \code{yrs_to_pith} in the modendro package by
  Colin Maher. }
\seealso{ \code{\link{read.pos}}, \code{\link{rcs}},
  \code{\link{po.to.wc}} }
\examples{
## A simulated core missing its inner 12 rings, so the true pith offset is
## 13. The missing rings average about 1 mm and the measured ones about
## 0.8 mm, so both estimates run high (16 and 15 with this seed).
set.seed(7)
w <- c(rnorm(12, 1, 0.1), rnorm(40, 0.8, 0.1))
rwl <- data.frame(SIM01A = w[-(1:12)], row.names = 1961:2000)
d2pith <- data.frame(series = "SIM01A", d2pith = sum(w[1:12]))
yrs.to.pith(rwl, d2pith)
yrs.to.pith(rwl, d2pith, method = "rings", n.rings = 5)
}
\keyword{ manip }
