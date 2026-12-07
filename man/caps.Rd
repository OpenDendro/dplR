\encoding{UTF-8}
\name{caps}
\alias{caps}
\title{ Cook and Peters Smoothing Spline with User-Specified Rigidity and Frequency Cutoff }
\description{
  Applies a smoothing spline to \code{\var{y}} with rigidity determined
  by two parameters: frequency response \code{\var{f}} at a wavelength
  of \code{\var{nyrs}} years.
}
\usage{
caps(y, nyrs = 32, f = 0.5)
}
\arguments{
  \item{y}{ a \code{numeric} vector, typically a tree-ring series, of at least 4 and at most 9003 values. }
  \item{nyrs}{ a nonzero number giving an \code{\var{nyrs}}-year spline, which sets its rigidity. It can be given three ways. A value greater than one is in years, so 32 gives a 32-year spline. A value greater than zero and up to one is a proportion of the length of the series, so 0.67 gives 0.67 * length(y), often called a 2/3 spline in the tree-ring literature, and 1 gives the full length. A negative value is a percent of the length of the series, as in ARSTAN, so -67 also gives a 67\% spline. When \code{\var{f}} is kept constant, a larger \code{\var{nyrs}} produces a more rigid spline.}
  \item{f}{ a number between 0 and 1 giving the frequency response at a wavelength of \code{\var{nyrs}} years.  When \code{\var{nyrs}} is kept constant, a smaller \code{\var{f}} produces a more rigid spline: At one extreme, \code{\var{f} = 0} causes the function to return the least-squares straight line fit to the data.  At the other extreme, as \code{\var{f}} approaches 1 the result approaches the natural spline, i.e. the function outputs \code{\var{y}}. The default value is 0.5 and shouldn't be changed without a good reason.}
}
\details{
  This applies the classic smoothing spline from Cook and Peters (1981). The rigidity of the spline has a frequency response of 50\% at a wavelength of \code{\var{nyrs}}. The references, of course, have more information.
  
  This function was introduced to \code{\var{dplR}} in version 1.7.3 and replaces the now defunct \code{\var{ffcsaps}}. Where \code{\var{ffcsaps}} was written entirely in R, \code{\var{caps}} is a wrapper for a Fortran subroutine from Ed Cook's ARSTAN program that is hundreds of times faster.
  
  The default value of \code{\var{nyrs}} was changed to 32 from 2/3 length of \code{\var{y}} in version 1.7.8 based on a suggestion from Klesse (2021).
  
  Note: \code{\var{nyrs}} is passed to the Fortran subroutine as an
  integer, so a fractional \code{\var{nyrs}} is truncated. This matters
  when \code{\var{nyrs}} is given as a proportion or percent of series
  length, which is rarely a whole number. The effect on the fitted curve
  is small but not zero; see the \dQuote{Mathematical Details} vignette
  for a worked comparison. \code{\var{caps}} stops if \code{\var{nyrs}}, after any
  conversion from a proportion or percent, truncates to less than a
  2-year spline. A 0-year spline used to return \code{NaN} and a 1-year
  spline a nearly flat line.

  Note: \code{\var{caps}} stops if there are any \code{NA} values in \code{\var{y}}. A smoothing spline through a series with missing values is not defined, and the caller has to decide what to do about the gap rather than have one chosen silently. Before version 1.8.0 such a call returned a vector of \code{NA}, which looked like an answer and was not. See examples, and \code{\link{fill.internal.NA}}.
}
\value{
  A filtered vector.
}
\references{
  Cook, E. R. and Kairiukstis, L. A., editors (1990) \emph{Methods of
    Dendrochronology: Applications in the Environmental Sciences}.
    Springer.  \acronym{ISBN-13}: 978-0-7923-0586-6.
    
  Cook, E. R. and Peters, K. (1981) The Smoothing Spline: A New Approach to Standardizing Forest Interior Tree-Ring Width Series for Dendroclimatic Studies. Tree-Ring Bulletin, 41, 45-53.

  Klesse, S. (2021) Critical Note on the Application of the "Two-Third"" Spline. Dendrochronologia Volume 65: 125786
}
\author{
  Fortran code provided by Ed Cook and adapted for dplR by Andy Bunn.
}

\seealso{ \code{\link{ads}} }

\note{
  The mathematical relationship between \code{\var{nyrs}},
  \code{\var{f}} and the spline's smoothing parameter, together with an
  empirical check of the frequency response and a demonstration that
  \code{\var{caps}} reproduces the deprecated \code{\var{ffcsaps}}, is
  given in the vignette: \code{vignette("math-dplR", package = "dplR")}.
}

\examples{library(graphics)
library(utils)

## Use first series from the Mesa Verde data set
data(co021)
series <- co021[, 1]
series <- series[!is.na(series)]
plot(series, type = "l", ylab = "Ring Width (mm)", col = "grey")
lines(caps(series, nyrs = 10), col = "red", lwd = 2)
lines(caps(series, nyrs = 100), col = "green", lwd = 2)
# A 67\% spline, given as a proportion or (as in ARSTAN) a negative percent
all.equal(caps(series, nyrs = 0.67), caps(series, nyrs = -67))
# The default, a 32-year spline since version 1.7.8
lines(caps(series), col = "blue", lwd = 2)
legend("topright",
       c("Series", "nyrs=10", "nyrs=100", "Default nyrs (32)"),
       fill=c("grey", "red", "green", "blue"))


## caps() needs a series with no missing values. Note that the example
## above drops the NA padding before fitting. A gap inside the measured
## span has to be dealt with deliberately: drop the series, or close the
## gap with fill.internal.NA().
y <- c(NA, NA, rnorm(100))
try(caps(y))
## fit over the measured values instead
head(caps(y[!is.na(y)]))

}
\keyword{ smooth }
