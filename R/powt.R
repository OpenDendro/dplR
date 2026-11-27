powt <- function (rwl, method = "cook", rescale = FALSE,
                  return.power=FALSE, boxcox = FALSE) 
{
  # add a check for negative nums
  if(any(rwl < 0, na.rm = TRUE)) {
    stop("'rwl' values cannot be negative")
  }
  # check to see that rwl is either a data.frame or a numeric vector
  if(!(is.data.frame(rwl) || (is.numeric(rwl) && is.vector(rwl))) )
    stop("'rwl' must be a data.frame or a numeric vector")
  if (!is.logical(rescale))
    stop("'rescale' must be either FALSE (the default) or TRUE")
  if (!is.logical(return.power))
    stop("'return.power' must be either FALSE (the default) or TRUE")
  if (!is.logical(boxcox) || length(boxcox) != 1 || is.na(boxcox))
    stop("'boxcox' must be either FALSE (the default) or TRUE")
  # rescale puts each series back on its own mean and sd, which undoes the
  # scale and shift that are the only difference between x^p and the
  # Box-Cox form within a series. Asking for both is asking for nothing.
  if (boxcox && rescale)
    stop("'boxcox = TRUE' and 'rescale = TRUE' cannot be used together: rescaling puts each series back on its own mean and sd, which removes the difference the Box-Cox form makes.")
  # get method
  if( !(is.character(method) && length(method) == 1) )
    stop("'method' must be a character vector of length 1")
  
  known.methods <- c("cook", "universal")
  
  method2 <- match.arg(arg = method,
                       choices = known.methods,
                       several.ok = FALSE)
  
  if (is.vector(rwl) && method2 != "cook") {
    stop("If rwl is a vector, method must be 'cook'")
  }
  
  if (boxcox) return(powtBoxcox(rwl, method2, return.power))

  # call function
  if (is.vector(rwl) && method2 == "cook") {
    res <- capPOWTseries(series = rwl, rescale = rescale, 
                         return.power = return.power)
  }
  
  if (is.data.frame(rwl) && method2 == "cook") {
    res <- capPOWT(rwl = rwl, rescale = rescale, 
                   return.power = return.power)
  }
  
  if (is.data.frame(rwl) && method2 == "universal") {
    res <- universalPOWT(rwl = rwl, rescale = rescale, 
                         return.power = return.power)
  }
  
  # rescale = TRUE puts each transformed series back on its original mean
  # and sd. A transform that makes a series less right-skewed (the log
  # especially) then stretches its lower tail below zero. Those values are
  # not ring widths: fine for indices by subtraction, but not for division
  # or for functions that expect ring widths.
  if (rescale) {
    vals <- if (return.power) res$transformed.data else res
    if (is.data.frame(vals) || is.matrix(vals)) {
      neg <- names(vals)[vapply(vals, function(x) any(x < 0, na.rm = TRUE),
                                logical(1))]
    } else {
      neg <- if (any(vals < 0, na.rm = TRUE)) "the series" else character(0)
    }
    if (length(neg) > 0) {
      warning("rescale = TRUE gave values below zero in ", length(neg),
              " series (", paste(neg, collapse = ", "), "). They are not ",
              "ring widths: use them with indices by subtraction ",
              "(e.g., detrend(difference = TRUE)), not by division.",
              call. = FALSE)
    }
  }
  return(res)
}


# Box-Cox form of the power transform: (x^p - 1)/p, log(x) where p <= 0.
# Within a series it is x^p up to a scale and a shift, so indices by
# subtraction differ only by that scale, but it is continuous in p, keeps
# the series in about log units near 1 mm, and keeps series with different
# powers on comparable scales. Plain x^p with a small p shrinks the spread
# by about p. p is fitted on the raw widths by the usual powt() methods.
# A zero ring has no log, so in a logged series the zeros are set to half
# the smallest ring above zero in the collection (the rule the signal-free
# paper used), and the function says so.
powtBoxcox <- function(rwl, method, return.power) {
  # Fit p with the usual code. Its warnings about logged series are kept;
  # the one about zeros becoming -Inf is replaced by the one below, since
  # here they do not.
  p <- withCallingHandlers(
    if (is.vector(rwl)) {
      capPOWTseries(series = rwl, return.power = TRUE)$power
    } else if (method == "cook") {
      capPOWT(rwl = rwl, return.power = TRUE)$power
    } else {
      universalPOWT(rwl = rwl, return.power = TRUE)$power
    },
    warning = function(w) {
      if (grepl("-Inf", conditionMessage(w), fixed = TRUE))
        invokeRestart("muffleWarning")
    })
  bc <- function(x, p) if (p <= 0) log(x) else (x^p - 1) / p
  vals <- if (is.vector(rwl)) rwl else unlist(rwl, use.names = FALSE)
  nz <- vals[!is.na(vals) & vals > 0]
  zero.sub <- if (length(nz) > 0) min(nz) / 2 else NA_real_
  if (is.vector(rwl)) {
    x <- rwl
    nzero <- if (p <= 0) sum(x == 0, na.rm = TRUE) else 0
    if (nzero > 0) x[!is.na(x) & x == 0] <- zero.sub
    res <- bc(x, p)
    fixed <- if (nzero > 0) "the series" else character(0)
  } else {
    pp <- rep_len(p, ncol(rwl))
    res <- rwl
    nzero <- 0
    fixed <- character(0)
    for (j in seq_len(ncol(rwl))) {
      x <- rwl[[j]]
      if (pp[j] <= 0 && any(x == 0, na.rm = TRUE)) {
        nzero <- nzero + sum(x == 0, na.rm = TRUE)
        fixed <- c(fixed, names(rwl)[j])
        x[!is.na(x) & x == 0] <- zero.sub
      }
      res[[j]] <- bc(x, pp[j])
    }
    class(res) <- c("rwl", "data.frame")
    if (method == "cook") names(p) <- names(rwl)
  }
  if (length(fixed) > 0) {
    warning(sprintf(ngettext(nzero,
                     "A zero ring has no log. %d zero ring in logged series (%s) was set to %g, half the smallest ring above zero, before the log. It is the narrowest value of its series; check it.",
                     "A zero ring has no log. %d zero rings in logged series (%s) were set to %g, half the smallest ring above zero, before the log. They are the narrowest values of those series; check them.",
                     domain = "R-dplR"),
                     nzero, paste(fixed, collapse = ", "), zero.sub),
            call. = FALSE)
  }
  if (return.power) {
    if (is.vector(rwl) || method != "cook") names(p) <- NULL
    res <- list(transformed.data = res, power = p)
  }
  res
}
