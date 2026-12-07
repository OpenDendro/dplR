`ads` <- function(y,nyrs0=50,pos.slope=TRUE){

  # set up
  nobs <- length(y)
  nyrs <- 1:nobs + nyrs0 - 1
  # some error checks
  ## AGB Dec 2026: the Fortran needs at least 4 values (given fewer it
  ## writes an error code into the first value and leaves the rest unset),
  ## and its work arrays have 9001 rows, of which it uses n - 2. This used
  ## to allow 3 values and up to 1e4, past the end of those arrays.
  if (nobs < 4) {
    stop("there must be at least 4 data points")
  }
  if (nobs > 9003) {
    stop("the spline can be fitted to at most 9003 values")
  }
  if(!is.numeric(nyrs0) || length(nyrs0) != 1 || nyrs0 <= 1){
    stop("'nyrs0' must be an integer greater than 1")
  }
  ## The Fortran reports a failure by writing a code into the first value
  ## and returning: -9998 for fewer than 4 values, -9999 when the band
  ## matrix is not positive definite. This used to test for a single value
  ## of 9999, which never matched, so a failed fit came back as a curve.
  callAds <- function(yy) {
    out <- .Call(dplR.c_ads_f,
                 y = as.double(yy),
                 n=as.integer(nobs),
                 stiffness = as.integer(nyrs),
                 res = as.double(rep(0,nobs)))
    if (out[1] == -9998) {
      stop("there must be at least 4 data points")
    }
    if (out[1] == -9999) {
      stop("the spline could not be fitted (SBR matrix not positive definite)")
    }
    out
  }
  # call the c that calls the f
  ySpl <- callAds(y)

  # If the user wants to constrain a positive slope at the end of the series
  # But what do you do if all the diffs are positive?
  # E.g. increasing slope for
  # whole spline? use first value?
  if(!pos.slope){
    # 1. Calc first diff of the existing spline (ySpl)
    ySplDiff <- c(0,diff(ySpl))
    # 2. Determine the last index where the spline changes slope
    ySplCutoff <- max(which(ySplDiff <= 0))
    # 3. Set the spline values from the cutoff to the end
    #    as the value at cuttoff.
    ySpl[ySplCutoff:nobs] <- ySpl[ySplCutoff]
    # 4. Rerun the ads on the splined data
    ySpl <- callAds(ySpl)
  }
  return(ySpl)
}
