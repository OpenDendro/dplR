\encoding{UTF-8}
\name{powt}
\alias{powt}
\title{Power Transformation of Tree-Ring Data}
\description{
  Power transformation of tree-ring width.
}
\usage{
powt(rwl, method = "cook", rescale = FALSE,
     return.power=FALSE, boxcox = FALSE)
}
\arguments{
  \item{rwl}{a \code{data.frame}, typically of raw tree-ring widths series, such 
  as that produced by \code{\link{read.rwl}} or \code{\link{read.fh}}}
    
  \item{method}{ a \code{character} vector to determine the transform
    method.  See details below.  Possible values are "cook" (the default)
    and "universal." Pattern matching is used.}

  \item{rescale}{ \code{logical} flag.  If \code{TRUE} then each transformed 
  series is rescaled to have the orginal mean and standard deviation of the 
  input data.  A transform that makes a series less skewed (the log especially)
  can then put its narrowest rings below zero; the function warns, naming the
  series.  Such values suit indices by subtraction, not division. See details. }

  \item{return.power}{ \code{logical} flag.  If \code{TRUE} then the power 
  estimate(s) is returned. }

  \item{boxcox}{ \code{logical} flag.  If \code{TRUE} the transform is
  written in Box-Cox form, \eqn{(R^p - 1)/p}{(R^p - 1)/p}, or \eqn{\log R}{log R}
  where \eqn{p \le 0}{p <= 0}, with zero rings in logged series set to half
  the smallest ring above zero.  The powers are the same as with
  \code{FALSE}.  Cannot be used with \code{rescale = TRUE}.  See details. }
}
\value{
  Either an object of class \code{c("rwl", "data.frame")} containing the 
  power transformed ring width series with the series in columns and the years 
  as rows or in the case of a single series, a possibly named vector of the same. 
  With class \code{rwl}, the series \acronym{ID}s are the column names and the 
  years are the row names.
  
  If \code{return.power=TRUE} the returned 
  object is a \code{list} containing the power transformed data and a 
  \code{numeric} with the power estimate(s) used to transform the data.
  
}
\details{
  In dendrochronology, ring width series are sometimes power transformed to 
  address heteroscedasticity. 
  
  The classic procedure used by \code{method="cook"} 
  is a variance stabilization technique implemented after
  Cook & Peters (1997): for each series a linear model is fitted on the
  logs of level and spread, where level is defined as the local mean
  \eqn{M_t = \left(R_t + R_{t-1}\right)/2}{M_t = (R_t + R_(t-1))/2} with
  ring widths R, and spread S is the local standard deviation defined as
  \eqn{S_t = \left|R_t - R_{t-1}\right|}{S_t = |R_t - R_(t-1)|}.  The
  regression coefficient b from a linear model  
  \eqn{\log S = k + b \log M}{log S = k + b log M} is then used for the 
  power transform \eqn{\star{R}_t = R_t^{1-b}}{R*_t = R_t^(1-b)}.
  When \eqn{1 - b \le 0}{1 - b <= 0} the spread grows at least as fast as
  the level, which no positive power can stabilize, so the series is log
  transformed with a warning that names it. Zero rings in a logged series
  become \code{-Inf}. The power returned with \code{return.power=TRUE} is
  the fitted \eqn{1 - b}{1 - b}, so a value at or below zero marks a
  logged series. Before \pkg{dplR} 1.9.0 the power was
  \eqn{|1 - b|}{|1 - b|}, which gave such series a weak positive power.

  The procedure above is modified with \code{method="universal"} where all samples
  are used simultaneously in a linear mixed-effects model with time (year)
  as a random effect: \code{lmer(log S ~ log M + (1|year)}. This "universal"
  approach allows for the common year effect across all of the
  series in \code{rwl}, since not every year has the same
  change in environmental conditions to the previous year. It fits a single
  power and applies it to every series. Trees can differ in how strongly
  their spread depends on their level, and the model has no term for each
  series, so the fitted slope mixes the relationship within series with the
  one between them. On data where the series differ, one power can leave
  much of the dependence in some series and over-correct others. For that
  reason \code{method="cook"} is the default, and \code{method="universal"}
  is best kept for collections where one power is expected to suit every
  tree. Before \pkg{dplR} 1.9.0 the default was \code{method="universal"}.
  
  With \code{boxcox = TRUE} each series is returned as
  \eqn{(R^p - 1)/p}{(R^p - 1)/p}, the Box-Cox form of the same power. Within a
  series this is \eqn{R^p}{R^p} up to a scale and a shift, so the powers and
  the shape of each series are unchanged, but it differs in three ways that
  matter for indices by subtraction (e.g., \code{detrend(difference = TRUE)}
  or \code{ssf(difference = TRUE)}). It is continuous in p, reaching the log
  as p goes to zero, so a series with p near zero is not set apart from one
  that is logged. Near 1 mm it reads in about log units, whatever p is. And
  with \code{method = "cook"} series with different powers stay on comparable
  scales. Plain \eqn{R^p}{R^p} with a small p shrinks the spread by about p,
  which makes a fixed stopping rule such as \code{ssf}'s \code{mad.threshold}
  easy to meet. A zero ring has no log, so in a series that is logged
  (\eqn{p \le 0}{p <= 0}) the zeros are set to half the smallest ring above
  zero in \code{rwl}, with a warning giving the count and the series. In a
  series with \eqn{p > 0}{p > 0} a zero becomes \eqn{-1/p}{-1/p} and is left
  as it is. \code{rescale = TRUE} would undo the scale and shift that make the
  Box-Cox form differ, so the two cannot be combined.

  The \code{rescale} argument will return the series with a mean and standard
  deviation that matches the input data. While this is a common convention,
  users should note that this can produce negative values which can be confusing
  if thought of as "ring widths."

}
\references{
  Cook, E. R. and Peters, K. (1997) Calculating unbiased
  tree-ring indices for the study of climatic and environmental
  change.  \emph{The Holocene}, \bold{7}(3), 361\enc{–}{--}370.
}

\author{
  Christian Zang implemented the Cook and Peters method. Stefan Klesse conceived
  and wrote the universal method. Patched and improved by Mikko Korpela and 
  Andy Bunn.
}

\examples{library(utils)
data(zof.rwl)
powtUniversal <- powt(zof.rwl, method = "universal")
powtCook <- powt(zof.rwl, method = "cook")

op <- par(no.readonly = TRUE)
par(mfcol = c(1, 3))
hist(summary(zof.rwl)$skew,
     breaks = seq(-2.25,2.25,by=0.25),
     main="Raw Data",xlab="Skew")
hist(summary(powtUniversal)$skew,
     breaks = seq(-2.25,2.25,by=0.25),
     main="Universal POWT",xlab="Skew")
hist(summary(powtCook)$skew,
     breaks = seq(-2.25,2.25,by=0.25),
     main="Cook POWT",xlab="Skew")
par(op) # restore graphical parameters

## The Box-Cox form of the same powers, for indices by subtraction
powtBC <- powt(zof.rwl, boxcox = TRUE)
zof.rwi <- detrend(powtBC, method = "Spline", difference = TRUE)
}
\keyword{manip}
