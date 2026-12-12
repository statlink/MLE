disc.mle <- function(x, distr = "poisson", N = NULL, type = 1, tol = 1e-07) {
  if ( distr == "poisson" ) {
    res <- Rfast::poisson.mle(x)
  } else if ( distr == "zip" ) {
    res <- Rfast::zip.mle(x, tol = tol)
  } else if ( distr == "ztp" ) {
    res <- Rfast::ztp.mle(x, tol = tol)
  } else if ( distr == "negbin" ) {
    res <- Rfast::negbin.mle(x, type = type, tol = tol)
  } else if ( distr == "binom" ) {
    res <- Rfast::binom.mle(x, N = N, tol = tol)
  } else if ( distr == "borel" ) {
    res <- Rfast::borel.mle(x)
  } else if ( distr == "geom" ) {
    res <- Rfast::geom.mle(x, type = type)
  } else if ( distr == "logseries" ) {
    res <- Rfast::logseries.mle(x, tol = tol)
  } else if ( distr == "betageom" ) {
    res <- Rfast::betageom.mle(x, tol = tol)
  } else if ( distr == "betabinom" ) {
    res <- Rfast::betabinom.mle(x, N = N, tol = tol)
  } else if ( distr == "gammapois" ) {
    res <- Rfast2::gammapois.mle(x, tol = tol)
  } else if ( distr == "skellam" ) {
    res <- .skellam.mle(x)
  } else if ( distr == "skellam.nr" ) {
    res <- .skellam.mle.nr(x)
  } else if ( distr == "gp" ) {
    res <- gp::gp.mle(x)
  } else if( distr == "cc" ) {
    res <- CCd::cc.mle(x)
  } else if( distr == "cc0" ) {
    res <- CCd::cc.mle0(x, tol = tol)
  } else if ( distr == "com-pois" ) {
    a <- COMPoissonReg::glm.cmp(x ~ 1)
	  param <- exp( a[[10]]$par )
	  names(param) <- c("lambda", "nu")
    loglik <- a[[ 9 ]]
	  res <- list(param = param, loglik = loglik)
  } else if ( distr == "zicom-pois" ) {
    a <- COMPoissonReg::glm.cmp(x ~ 1, formula.p = ~1)
	  param <- exp( a[[12]]$par )
	  names(param) <- c("lambda", "nu", "p")
    loglik <- a[[ 11 ]]
	  res <- list(param = param, loglik = loglik)
  } else if ( distr == "tppxg" ) {
    res <- TPXG::tppxg.mle(x)
  } else if ( distr == "tpxg" ) {
    res <- TPXG::tpxg.mle(x)
  }

  res
}



.skellam.mle <- function(x) {

  n <- length(x)
  sx <- sum(x)
  sx2 <- sx / 2
  mx <- sx / n
  theta <- stats::var(x)/2  - mx/2

  skel <- function(theta) {
    a <- 2 * sqrt(theta^2 + theta * mx)
    n * 2 * theta + sx - sx2 * log(1 + mx / theta) -
    sum( log( besselI(a, x, expon.scaled = TRUE) ) ) - n * a
  }
  suppressWarnings( mod <- optim(theta, skel, control = list(maxit = 5000) ) )
  param <- c( mod$par + mx, mod$par )
  names(param) <- c("mu 1", "mu 2")
  list(param = param, loglik = -mod$value)

}


.skellam.mle.nr <- function(x, tol = 1e-07) {

  n <- length(x)
  sx <- sum(x)
  sx2 <- sx / 2
  mx <- sx / n
  n2 <-  - 2 * n
  theta <- var(x)/2  - mx/2

  ym1 <- x - 1   ;   ym2 <- x - 2
  yp1 <- x + 1   ;   yp2 <- x + 2

  a <- 2 * sqrt(theta^2 + theta * mx)
  iay <- besselI(a, x, expon.scaled = TRUE)
  dera <- (4 * theta + 2* mx)/a
  dera2 <- (4 - dera^2 )/a
  lik1 <-  - n * 2 * theta - sx + sx2 * log1p(mx / theta) + sum( log(iay) ) + n * a
  ep <- ( besselI(a, ym1, expon.scaled = TRUE) + besselI(a, yp1, expon.scaled = TRUE) ) / iay
  der <- n2 - sx * 2 * mx / a^2 + 0.5 * sum(ep) * dera
  der2 <- sx2 * mx * ( 2 * theta + mx ) / ( theta^2 + theta * mx )^2 +
    0.25 * sum( ( besselI(a, ym2, expon.scaled = TRUE) + 2 * iay +  besselI(a, yp2, expon.scaled = TRUE) ) / iay ) * dera^2 -
    0.25 * sum( ep^2 ) * dera^2 + 0.5 * sum(ep) * dera2
  theta <- theta - der/der2
  lik2 <-  - n * 2 * theta - sx + sx2 * log1p(mx / theta) + sum( log(iay) ) + n * a

  i <- 2
  while ( abs(lik2 - lik1) > tol ) {
    i <- i + 1
    lik1 <- lik2
    a <- 2 * sqrt(theta^2 + theta * mx)
    iay <- besselI(a, x, expon.scaled = TRUE)
    dera <- (4 * theta + 2* mx)/a
    dera2 <- (4 - dera^2 )/a
    ep <- ( besselI(a, ym1, expon.scaled = TRUE) + besselI(a, yp1, expon.scaled = TRUE) ) / iay
    der <- n2 - sx * 2 * mx / a^2 + 0.5 * sum(ep) * dera
    der2 <- sx2 * mx * ( 2 * theta + mx ) / ( theta^2 + theta * mx )^2 +
      0.25 * sum( ( besselI(a, ym2, expon.scaled = TRUE) + 2 * iay +  besselI(a, yp2, expon.scaled = TRUE) ) / iay ) * dera^2 -
      0.25 * sum( ep^2 ) * dera^2 + 0.5 * sum(ep) * dera2
    theta <- theta - der/der2
    lik2 <-  - n * 2 * theta - sx + sx2 * log1p(mx / theta) + sum( log(iay) ) + n * a
  }

  param <- c(theta + mx, theta)
  names(param) <- c("mu 1", "mu 2")
  list(loglik = lik2, iters = i, param = param)
}



