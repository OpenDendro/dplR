`caps` <- function(y, nyrs=32, f= 0.5)
{
  y <- as.numeric(y)
  ## If as.numeric() does not signal an error, it is unlikely that
  ## the result would not be numeric, but...
  if(!is.numeric(y)) stop("'y' must be coercible to a numeric vector")
  
  ## AGB Sep 2026: refuse NA rather than propagating it. The spline routine
  ## carries NA through and hands back a full-length vector of NA, which looks
  ## like an answer and is not one -- a caller that divides by it gets a series
  ## of NA and no indication why. A smoothing spline through a series with
  ## missing values is not defined, and the caller is the one who has to decide
  ## what to do about the gap: drop the series, fill it with
  ## fill.internal.NA(), or fit over a complete span. This is the same contract
  ## detrend() has always had, stated one level down where the curve is fitted.
  if (anyNA(y)) stop("'y' must not contain NA")

  nobs <- length(y)
  
  ## AGB Dec 2026: the Fortran needs at least 4 values. Given 3 it wrote
  ## an error code into the first value and returned, the rest of the
  ## result was never set, and caps() handed back that memory as a curve
  ## (found by CRAN's valgrind check on 1.9.0).
  if (nobs < 4) stop("there must be at least 4 data points")
  ## The Fortran's work array has 9001 rows and uses n - 2 of them. A
  ## longer series would write past its end.
  if (nobs > 9003) stop("the spline can be fitted to at most 9003 values")
  
  if(!is.numeric(f) || length(f) != 1 || f < 0 || f > 1)
    stop("'f' must be a number between 0 and 1")
  
  if(!is.numeric(nyrs) || length(nyrs) != 1 || !is.finite(nyrs) ||
     nyrs == 0)
    stop("'nyrs' must be a single nonzero number")

  ## AGB Nov 2026: three ways to give an n-year spline, the same rule as
  ## dplPy's get_period(). A negative nyrs is a percent of the series
  ## length, as in ARSTAN (nyrs = -67 is a 67% spline). A value in (0, 1]
  ## is a proportion of the length (0.67, so nyrs = 1 is 100%). Above 1 it
  ## is years.
  nyrs.in <- nyrs
  if(nyrs < 0)
    nyrs <- abs(nyrs) / 100 * nobs
  else if(nyrs <= 1)
    nyrs <- nyrs * nobs

  ## The Fortran takes nyrs as an integer. Below a 2-year spline the
  ## fit is not defined: 0 returns NaN and 1 a near-flat line, both of
  ## which look like answers. Refuse rather than hand them back.
  if(as.integer(nyrs) < 2)
    stop(gettextf("'nyrs' = %s gives a %s-year spline for a series of length %d; the spline needs at least 2 years",
                  format(nyrs.in), format(signif(nyrs, 4)), nobs),
         domain = NA)

  if(nyrs > nobs)
    warning("Spline stiffness (nyrs) is greater than the length of series (y)")

  ## f = 1 is the natural spline, which passes through the data. The
  ## Fortran cannot fit it (the smoothing parameter is infinite), so
  ## return the data without calling it.
  if(f == 1){
    return(y)
  }

  ySpl <-.Call(dplR.c_caps_f,
               y = as.double(y),
               n=as.integer(nobs),
               stiffness = as.integer(nyrs),
               pct = as.double(f),
               res = as.double(rep(0,nobs)))
  ## The Fortran reports a failure by writing a code into the first value
  ## and returning without the rest: -9998 for fewer than 4 values (caught
  ## above) and -9999 when the band matrix is not positive definite. This
  ## used to test for a single value of 9999, which never matched, so a
  ## failed fit came back looking like a curve.
  if(ySpl[1] == -9998){
    stop("there must be at least 4 data points")
  }
  if(ySpl[1] == -9999){
    stop("the spline could not be fitted (SBR matrix not positive definite)")
  }
  return(ySpl)
}
