################################################
##              helper functions              ##
################################################

# logistic function
logistic <- function(scores) {
  log(scores/(1-scores))
}


# logit swing function
logitSwing <- function(sum, scores, eps = 1e-12) {
  lower = 0
  upper = 1000
  
  while(upper - lower > eps) {
    mid <- (lower + upper)/2
    
    if(sum(1/(1 + mid*(1-scores)/scores)) > sum)
      lower <- mid
    else
      upper <- mid
    
  }
  
  return(1/(1 + mid*(1- scores)/scores))
}

# sigmoid function
sigmoid <- function(x) {1/(1 + exp(-x))}

# true data likelihood
lik <- function(beta, data) {
  
  precinctLogProbs <- sapply(data, FUN = function(data.p) {
    dpbinom(x = data.p$D, probs = sigmoid(data.p$mm %*% beta), log = TRUE, method = "Convolve")
  })
  
  precinctLogProbs[is.infinite(precinctLogProbs)] <- -1000
  sum(precinctLogProbs)
  
}

# approx data likelihood
lik.approx <- function(beta, data) {
  
  precinctLogProbs <- sapply(data, FUN = function(data.p) {
    probs <- sigmoid(data.p$mm %*% beta)
    dnorm(x = data.p$D, mean = sum(probs), sd = sqrt(sum(probs*(1-probs))), log = TRUE)
  })
  
  sum(precinctLogProbs)
}

# function to compute normally approximated gradient
grad.approx <- function(beta, data) {
  
  precinctGrads <- sapply(1:length(data), FUN = function(i) {
    
    # compute the mean and variance
    dat <- data[[i]]
    probs <- sigmoid(dat$mm %*% beta)
    mean <- sum(probs)
    sigmaSq <- sum(probs*(1-probs))
    
    D <- dat$D
    mm <- dat$mm
    
    # compute the gradient
    term1 <- 1/sigmaSq*(D-mean)*
      colSums(mm*rep(probs*(1-probs), length = nrow(mm)))
    term2 <- -1/2*((D - mean)^2/sigmaSq^2 - 1/sigmaSq)*
      colSums(mm*rep((2*probs - 1)*probs*(1-probs), length = nrow(mm)))
    
    grad <- term1 + term2
    
  })
  
  return(rowSums(precinctGrads))
  
}

# hessian for one precinct
computeHess.onePrecinct <- function(beta, precinct) {
  
  # get the data
  D <- precinct$D
  dm <- precinct$mm
  
  # compute the mean and variance
  probs <- sigmoid(dm %*% beta)
  mu <- sum(probs)
  sigmaSq <- sum(probs*(1-probs))
  
  # get the basic building blocks
  x <- t(rep(1, nrow(dm)) %*% (dm*rep(probs*(1-probs), length = nrow(dm))))
  y <- t(rep(1, nrow(dm)) %*% (dm*rep(probs*(1 - probs)*(1 - 2*probs), length = nrow(dm))))
  z <- x + (D - mu)/sigmaSq * y
  
  # compute each term
  hess <- -((1/2/sigmaSq - (D - mu)^2/2/sigmaSq^2)*t(dm) %*% (dm*rep(probs*(1-probs)*(1 + 6*(probs-1)*probs), length = nrow(dm))) -
              (D - mu)/sigmaSq * t(dm) %*% (dm*rep(probs*(1 - probs)*(1 - 2*probs), length = nrow(dm))) -
              1/2/sigmaSq^2 * y %*% t(y) +
              1/sigmaSq* z %*% t(z))
  
  return(hess)
}

# better function to compute hessian
hess.approx <- function(beta, data) {
  
  res <- lapply(1:length(data), FUN = function(i) {
    computeHess.onePrecinct(beta, data[[i]])
  })
  
  Reduce('+', res)
  
}
