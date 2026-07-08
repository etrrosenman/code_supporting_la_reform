###############################################
##             compute crosstabs             ##
###############################################

# race crosstabs
race_crosstabs <- function(data, score_list) {
  wmean <- function(w, x) if (sum(w) > 0) sum(w * x) / sum(w) else NA_real_
  long_df <- purrr::map_dfr(score_list, function(score_vec) {
    idx <- !is.na(data[[score_vec]]); d <- data[idx, ]
    oth_w <- 1 - d$pred.whi - d$pred.bla - d$pred.his - d$pred.asi
    tibble(
      whi = wmean(d$pred.whi, d[[score_vec]]),
      bla = wmean(d$pred.bla, d[[score_vec]]),
      his = wmean(d$pred.his, d[[score_vec]]),
      asi = wmean(d$pred.asi, d[[score_vec]]),
      oth = wmean(oth_w,      d[[score_vec]])
    )
  }, .id = "score_name") |>
    tidyr::pivot_longer(-score_name, names_to = "group", values_to = "value") |>
    tidyr::pivot_wider(names_from = score_name, values_from = value)
  
  names(long_df)[-1] <- unlist(score_list)
  long_df
}


##################################################
##         compute % of each group that         ##
##         voted for the losing candidate       ##
##################################################

compute_agreement_by_group <- function(data, score_names,
                                       groups = c("whi", "bla", "his", "asi")) {
  
  results <- map_dfr(score_names, function(score_col) {
    
    score_sym <- sym(score_col)
    
    coalitions <- data %>%
      filter(!is.na(district)) %>%
      group_by(district) %>%
      summarise(
        overall = mean(!!score_sym, na.rm = TRUE),
        count = n(),
        whiShifted = sum(pred.whi * !!score_sym, na.rm = TRUE) / sum(pred.whi, na.rm = TRUE),
        blaShifted = sum(pred.bla * !!score_sym, na.rm = TRUE) / sum(pred.bla, na.rm = TRUE),
        hisShifted = sum(pred.his * !!score_sym, na.rm = TRUE) / sum(pred.his, na.rm = TRUE),
        asiShifted = sum(pred.asi * !!score_sym, na.rm = TRUE) / sum(pred.asi, na.rm = TRUE),
        othShifted = sum((1 - pred.whi - pred.bla - pred.his - pred.asi) * 
                           !!score_sym, na.rm = TRUE) / 
          sum(1 - pred.whi - pred.bla - pred.his - pred.asi, na.rm = TRUE),
        
        whiShare = mean(pred.whi, na.rm = TRUE),
        blaShare = mean(pred.bla, na.rm = TRUE),
        hisShare = mean(pred.his, na.rm = TRUE),
        asiShare = mean(pred.asi, na.rm = TRUE),
        othShare = mean(1 - pred.whi - pred.bla - pred.his - pred.asi, na.rm = TRUE)
        
      ) %>%
      ungroup()
    
    voted_for_district_loser <- map_dbl(groups, function(g) {
      shifted <- coalitions[[paste0(g, "Shifted")]]
      share <- coalitions[[paste0(g, "Share")]]
      overall <- coalitions$overall
      weights <- coalitions$count * share
      
      aligned <- ifelse(overall > 0.5, 1 - shifted, shifted)
      sum(weights * aligned, na.rm = TRUE) / sum(weights, na.rm = TRUE)
    })
    
    tibble(
      group = groups,
      score = score_col,
      value = voted_for_district_loser
    )
  })
  
  results %>%
    pivot_wider(names_from = score, values_from = value) %>%
    arrange(group)
}

######################################################
##          ecological inference functions          ##
######################################################

# fit the EI model
fit_ei_model <- function(data, tally, predVars = NULL, logitSwing = TRUE) {
  
  # prep the data
  data <- lapply(data, FUN = function(x) {
    
    x$D <- x$shares[[tally]]
    if(!is.null(predVars)) {
      x$mm <- x$mm[,c(TRUE, grepl(paste0("^", predVars, collapse = "|"), 
                                  colnames(x$mm))[-1])]
    }
    x
  })

  fitData <- data[sapply(data, FUN = function(x) {!is.na(x$D)})]
  
  # fit the model
  beta <- mleEI(fitData)
  
  # return the scores
  scores <- do.call(c, lapply(data, FUN = function(x) {
    
    # build the model matrix
    x$mm <- x$mm[,c(TRUE, grepl(paste0("^", predVars, collapse = "|"), 
                                colnames(x$mm_reg))[-1])]
    # score everyone 
    if(!is.na(x$D)) {
      s <- as.vector(1/(1 + exp(-x$mm %*% beta)))
      if(logitSwing) 
        logitSwing(x$D, s)
      else
        s
      
    } else
      rep(NA, nrow(x$mm))
    
  }))
  
  return(scores)
}

# fit the (unpenalized) EI model via Newton + Armijo fallback
mleEI <- function(data, 
                  eps = 1e-2, maxIters = 100,
                  alpha_init = 1, rho = 0.5, c = 1e-4) {
  
  # ----- Setup -----
  p <- ncol(data[[1]]$mm)
  beta <- numeric(p)                 # start at 0 vector
  nm <- colnames(data[[1]]$mm)
  g <- rep(Inf, p)
  
  # helpers to pretty-print
  loglik_val <- function(b) lik.approx(b, data)
  grad_val   <- function(b) grad.approx(b, data)
  hess_val   <- function(b) hess.approx(b, data)
  
  # ----- Optimization Loop -----
  iter <- 1
  while ((m <- sqrt(sum(g^2))) > eps && iter <= maxIters) {
    #cat("Iteration:", iter, "\n")
    lik_curr <- loglik_val(beta)
    #cat("Log-likelihood:", lik_curr, "\n")
    #cat("Grad norm:", m, "\n")
    v <- beta; names(v) <- nm; #print(v)
    
    # Newton step
    g <- grad_val(beta)
    H <- hess_val(beta)
    step <- tryCatch(-solve(H, g), error = function(e) NA)
    
    # decide whether to take Newton step or fallback to gradient ascent
    take_newton <- FALSE
    if (!any(is.na(step))) {
      newLik_try <- tryCatch(loglik_val(beta + step), error = function(e) NA)
      take_newton <- !is.na(newLik_try) && newLik_try >= lik_curr
    }
    
    if (take_newton) {
      beta <- beta + step
    } else {
      # Armijo backtracking line search along gradient direction
      direction <- g
      alpha <- alpha_init
      armijo_rhs <- lik_curr + c * alpha * sum(g * direction)
      lik_try <- tryCatch(loglik_val(beta + alpha * direction), error = function(e) NA)
      
      while (is.na(lik_try) || is.na(armijo_rhs) || lik_try < armijo_rhs) {
        alpha <- rho * alpha
        if (alpha < 1e-10) break
        armijo_rhs <- lik_curr + c * alpha * sum(g * direction)
        lik_try <- tryCatch(loglik_val(beta + alpha * direction), error = function(e) NA)
      }
      
      beta <- beta + alpha * direction
    }
    
    iter <- iter + 1
    g <- grad_val(beta)  # refresh for loop condition/printout
  }
  
  # ----- Final Output -----
  names(beta) <- nm
  cat("\nFinal beta (unpenalized):\n")
  print(beta)
  return(beta)
}
