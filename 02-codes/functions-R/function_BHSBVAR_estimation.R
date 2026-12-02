sub_func_BH_SBVAR_perso <- function (y, nlags, pA, pdetA = NULL, pH = NULL, pP = NULL, pP_sig = NULL, 
                                     pR_sig = NULL, kappa1 = NULL, itr = 5000, burn = 0, thin = 1, 
                                     cri = 0.95, print_plots = TRUE) {
  results <- tryCatch(expr = {
    if (is.null(pdetA)) {
      pdetA <- array(data = NA_real_, dim = c(1, 1, 6))
    }
    if (is.null(pH)) {
      pH <- array(data = NA_real_, dim = c(ncol(y), ncol(y), 
                                           6))
    }
    if (is.null(pP) | is.null(pP_sig)) {
      pP <- matrix(data = 0, nrow = ((nlags * ncol(y)) + 
                                       1), ncol = ncol(y))
      pP_sig <- matrix(data = 0, nrow = ((nlags * ncol(y)) + 
                                           1), ncol = ((nlags * ncol(y)) + 1))
    }
    if (is.null(pR_sig)) {
      pR_sig <- array(data = 0, dim = c(((nlags * ncol(y)) + 
                                           1), ((nlags * ncol(y)) + 1), ncol(y)))
    }
    if (is.null(kappa1)) {
      kappa1 <- matrix(data = 0, nrow = 1, ncol = ncol(y))
    }
    test <- BHSBVAR:::arguments_check(y = y, nlags = nlags, pA = pA, 
                            pdetA = pdetA, pH = pH, pP = pP, pP_sig = pP_sig, 
                            pR_sig = pR_sig, kappa1 = kappa1, itr = itr, burn = burn, 
                            thin = thin, cri = cri)
    if (test != "pass") {
      stop(test)
    }
    ci <- (1 - ((1 - cri)/2))
    scale_ar <- diag(x = c(pA[, , 8])[which(!is.na(c(pA[, 
                                                      , 1])))], nrow = length(which(!is.na(c(pA[, , 1])))), 
                     ncol = length(which(!is.na(c(pA[, , 1])))))
    pA <- pA[, , 1:7]
    if (is.null(colnames(y))) {
      colnames(y) <- paste("y", 1:ncol(y), sep = "")
    }
    else {
      colnames(y) <- make.names(names = colnames(y), unique = TRUE)
    }
    rownames(y) <- NULL
    varnames <- colnames(y)
    list1 <- BHSBVAR:::getXY(data1 = y, nlags = nlags)
    x1 <- list1$X
    y1 <- list1$Y
    omega <- ((t(y1) %*% y1) - (t(y1) %*% x1) %*% solve(t(x1) %*% 
                                                          x1) %*% t(t(y1) %*% x1))/nrow(y1)
    ee <- matrix(data = NA_real_, nrow = nrow(y1), ncol = ncol(y1), 
                 dimnames = list(rownames(y1), varnames))
    for (i in 1:ncol(y1)) {
      xx <- cbind(x1[, seq(from = i, to = (ncol(x1) - 1), 
                           by = ncol(y1))], 1)
      yy <- matrix(data = y1[, i], ncol = 1)
      phi <- solve((t(xx) %*% xx), (t(xx) %*% yy))
      ee[, i] <- yy - (xx %*% phi)
    }
    somega <- (t(ee) %*% ee)/nrow(ee)
    startvalues <- c(pA[, , 3])[which(!is.na(c(pA[, , 1])))]
    A_optim <- list(par = NULL, value = NULL, counts = NULL, 
                    convergence = 1, message = NULL,
                    hessian = diag(x = 1, 
                                   nrow = length(startvalues), ncol = length(startvalues)))
    post_A_optim <- BHSBVAR:::post_A_optim
    A_optim[c("par", "value", "counts", "convergence", "message")] <-
      stats::optim(par = startvalues, 
                   fn = post_A_optim, pA = pA, pdetA = pdetA, pH = pH, 
                   pP = pP, pP_sig = pP_sig, pR_sig = pR_sig, kappa1 = kappa1, 
                   y1 = y1, x1 = x1, omega = omega, somega = somega, 
                   nlags = nlags, method = "Nelder-Mead",
                   control = list(maxit = 2500))[c("par", 
                                                   "value", "counts", "convergence", "message")]
    if (A_optim$convergence != 0) {
      if ((all(!is.null(A_optim$par))) && (all(is.finite(A_optim$par)))) {
        A_optim[c("par", "value", "counts", "convergence", 
                  "message")] <- stats::optim(par = A_optim$par, 
                                              fn = post_A_optim, pA = pA, pdetA = pdetA, 
                                              pH = pH, pP = pP, pP_sig = pP_sig, pR_sig = pR_sig, 
                                              kappa1 = kappa1, y1 = y1, x1 = x1, omega = omega, 
                                              somega = somega, nlags = nlags, method = "Nelder-Mead", 
                                              control = list(maxit = 500))[c("par", "value", 
                                                                             "counts", "convergence", "message")]
      }
      else {
        stop("Optimization routine convergence was not successful.")
      }
    }
    if (A_optim$convergence != 0) {
      stop("Optimization routine convergence was not successful.")
    }
    A_optim$hessian <- stats::optimHess(par = A_optim$par, 
                                        fn = post_A_optim, pA = pA, pdetA = pdetA, pH = pH, 
                                        pP = pP, pP_sig = pP_sig, pR_sig = pR_sig, kappa1 = kappa1, 
                                        y1 = y1, x1 = x1, omega = omega, somega = somega, 
                                        nlags = nlags)
    A_temp <- c(pA[, , 3])
    A_temp[which(!is.na(c(pA[, , 1])))] <- A_optim$par
    A_start <- matrix(data = A_temp, nrow = dim(pA)[1], ncol = dim(pA)[2], 
                      dimnames = list(varnames, varnames))
    H_max <- solve(A_start)
    for (i in 1:nrow(pA)) {
      for (j in 1:ncol(pA)) {
        if ((!is.na(pA[i, j, 1])) && ((pA[i, j, 1] == 
                                         0) | (pA[i, j, 1] == 2) | (pA[i, j, 1] == 3)) && 
              (!is.na(pA[i, j, 2])) && (A_start[i, j] != 
                                          0) && (pA[i, j, 2] != (A_start[i, j]/abs(A_start[i, 
                                                                                           j])))) {
          warning("Optimization routine produced values for the elements in A that are not consistent with sign restrictions.", 
                  immediate. = TRUE)
        }
        if ((!is.na(pH[i, j, 1])) && ((pH[i, j, 1] == 
                                         0) | (pH[i, j, 1] == 2) | (pH[i, j, 1] == 3)) && 
              (!is.na(pH[i, j, 2])) && (H_max[i, j] != 0) && 
              (pH[i, j, 2] != (H_max[i, j]/abs(H_max[i, j])))) {
          warning("Optimization routine produced values for the elements in H that are not consistent with sign restrictions.", 
                  immediate. = TRUE)
        }
      }
    }
    if ((!is.na(pdetA[1, 1, 1])) && ((pdetA[1, 1, 1] == 0) | 
                                       (pdetA[1, 1, 1] == 2) | (pdetA[1, 1, 1] == 3)) && 
          (!is.na(pdetA[1, 1, 2])) && (pdetA[1, 1, 2] != (det(A_start)/abs(det(A_start))))) {
      warning("Optimization routine produced values for the determinant of A that are not consistent with sign restrictions.", 
              immediate. = TRUE)
    }
    H0 <- A_optim$hessian
    if (min(eigen(solve(H0))[[1]]) > 0) {
      PH <- t(chol(solve(H0)))
    }
    else {
      PH <- diag(x = 1, nrow = nrow(H0))
    }
    scale1 <- PH * scale_ar
    results <- BHSBVAR:::MAIN(y1 = y1, x1 = x1, omega = omega, somega = somega, 
                    nlags = nlags, pA = pA, pdetA = pdetA, pH = pH, pP = pP, 
                    pP_sig = pP_sig, pR_sig = pR_sig, kappa1 = kappa1, 
                    A_start = A_start, itr = itr, burn = burn, thin = thin, 
                    scale1 = scale1, ci = ci)
    dimnames(results$y) <- dimnames(y1)
    dimnames(results$x) <- dimnames(x1)
    dimnames(results$pA) <- list(varnames, paste0(varnames, 
                                                  "_Eq"), c("Dist", "Sign", "Posn", "Dist_Arg1", "Dist_Arg2", 
                                                            "Dist_Arg3", "LR"))
    dimnames(results$pdetA) <- list("detA", "detA", c("Dist", 
                                                      "Sign", "Posn", "Dist_Arg1", "Dist_Arg2", "Dist_Arg3"))
    dimnames(results$pH) <- list(varnames, paste0(varnames, 
                                                  "_Eq"), c("Dist", "Sign", "Posn", "Dist_Arg1", "Dist_Arg2", 
                                                            "Dist_Arg3"))
    dimnames(results$pP) <- list(colnames(x1), paste0(varnames, 
                                                      "_Eq"))
    dimnames(results$pP_sig) <- list(colnames(x1), colnames(x1))
    dimnames(results$pR) <- list(colnames(x1), paste0(varnames, 
                                                      "_Eq"), paste0(varnames, "_Eq"))
    dimnames(results$pR_sig) <- list(colnames(x1), colnames(x1), 
                                     paste0(varnames, "_Eq"))
    dimnames(results$tau1) <- list(varnames, varnames)
    dimnames(results$kappa1) <- list(varnames, varnames)
    dimnames(results$A_start) <- list(varnames, paste0(varnames, 
                                                       "_Eq"))
    dimnames(results$A) <- list(varnames, paste0(varnames, 
                                                 "_Eq"), paste0(c(((1 - ci) * 100), 50, (ci * 100)), 
                                                                "%"))
    dimnames(results$detA) <- list("detA", "detA", paste0(c(((1 - 
                                                                ci) * 100), 50, (ci * 100)), "%"))
    dimnames(results$H) <- list(varnames, paste0(varnames, 
                                                 "_Eq"), paste0(c(((1 - ci) * 100), 50, (ci * 100)), 
                                                                "%"))
    dimnames(results$B) <- list(colnames(x1), paste0(colnames(y1), 
                                                     "_Eq"), paste0(c(((1 - ci) * 100), 50, (ci * 100)), 
                                                                    "%"))
    dimnames(results$Phi) <- list(colnames(x1), paste0(colnames(y1), 
                                                       "_Eq"), paste0(c(((1 - ci) * 100), 50, (ci * 100)), 
                                                                      "%"))
    dimnames(results$D) <- list(varnames, paste0(varnames, 
                                                 "_Eq"), paste0(c(((1 - ci) * 100), 50, (ci * 100)), 
                                                                "%"))
    dimnames(results$A_den$hori) <- list(varnames, paste0(varnames, 
                                                          "_Eq"), NULL)
    dimnames(results$A_den$vert) <- list(varnames, paste0(varnames, 
                                                          "_Eq"), NULL)
    dimnames(results$detA_den$hori) <- list("detA", "detA", 
                                            NULL)
    dimnames(results$detA_den$vert) <- list("detA", "detA", 
                                            NULL)
    dimnames(results$H_den$hori) <- list(varnames, paste0(varnames, 
                                                          "_Eq"), NULL)
    dimnames(results$H_den$vert) <- list(varnames, paste0(varnames, 
                                                          "_Eq"), NULL)

    if (print_plots == TRUE) {
      BHSBVAR:::Line_Plots(raw_array = results$A_chain, priors_array = results$pA, 
                           prior_name = "pA")
      BHSBVAR:::ACF_Plots(raw_array = results$A_chain, priors_array = results$pA, 
                          prior_name = "pA")
    }
   
    return(results)
  }, error = function(e) {
    e
  })
  return(results)
}


func_BHSBVAR_structural_shocks <- function(BHSBVAR_estimation, shocknames) {
  Y <- BHSBVAR_estimation$y
  X <- BHSBVAR_estimation$x

  n_draws <- dim(BHSBVAR_estimation$A_chain)[3]
  T_eff   <- nrow(Y)
  n_vars  <- ncol(Y)

  # Tableau 3D pour stocker les chocs de chaque tirage (T_eff x 4 x n_draws)
  U_chain <- array(NA, dim = c(T_eff, n_vars, n_draws))

  for (m in 1:n_draws) {
    A_m <- BHSBVAR_estimation$A_chain[, , m]
    B_m <- BHSBVAR_estimation$B_chain[, , m]
    
    # Chocs bruts pour le tirage m
    u_m <- Y %*% t(A_m) - X %*% B_m
    
    # Standardisation par l'écart-type structurel (racine de la diagonale de D_m)
    # (Baumeister & Hamilton standardisent les chocs pour qu'ils soient en écarts-types)
    D_m <- BHSBVAR_estimation$D_chain[, , m]
    U_chain[, , m] <- sweep(u_m, 2, sqrt(diag(D_m)), FUN = "/")
  }

  # Médiane a posteriori point par point à travers les tirages MCMC
  U_median <- apply(U_chain, c(1, 2), median)

  # (Optionnel) Bandes de crédibilité à 68%
  U_low16  <- apply(U_chain, c(1, 2), quantile, probs = 0.16)
  U_high84 <- apply(U_chain, c(1, 2), quantile, probs = 0.84)

  # Création du tibble final
  df_shocks <- as_tibble(U_median, .name_repair = "minimal")
  colnames(df_shocks) <- shocknames

  return(df_shocks)
}




func_BHSVAR_estimation <- function(df, variables, shocknames = NULL, pA,
                                   lambda0 = 0.5, lambda1 = 1, lambda3 = 100,
                                   pdetA = NULL, pH = NULL, pR_sig = NULL,
                                   kappa1_val = 0.5, nlags = 4, itr = 200000, burn = 100000,
                                   thin = 20, cri = 0.95, save_path_estimation = NULL,
                                   save_path_df_shocks = NULL, return = TRUE,
                                   print_plots = TRUE
                                   ) {
  y_0 <-
    df |>
    select(time, all_of(variables)) |>
    drop_na()

  df_time <-
    y_0 |>
    select(time) |>
    filter(row_number() > nlags)
  
  ## # Remove the first columns that has to be the date variable
  y <-
    y_0 |>
    select(!time) |>
    as.matrix()
  ## y <- y_0
  
  pP <- matrix(data = 0, nrow = ((nlags * ncol(pA)) + 1), ncol = ncol(pA))
  pP[1:nrow(pA), 1:ncol(pA)] <-
    diag(x = 1, nrow = nrow(pA), ncol = ncol(pA))
  x1 <- 
    matrix(data = NA, nrow = (nrow(y) - nlags), 
           ncol = (ncol(y) * nlags))
  for (k in 1:nlags) {
    x1[, (ncol(y) * (k - 1) + 1):(ncol(y) * k)] <-
      y[(nlags - k + 1):(nrow(y) - k),]
  }
  x1 <- cbind(x1, 1)
  colnames(x1) <- 
    c(paste(rep(colnames(y), nlags),
            "_L",
            sort(rep(seq(from = 1, to = nlags, by = 1), times = ncol(y)),
                 decreasing = FALSE),
            sep = ""),
      "cons")
  y1 <- y[(nlags + 1):nrow(y),]
  ee <- matrix(data = NA, nrow = nrow(y1), ncol = ncol(y1))
  for (i in 1:ncol(y1)) {
    xx <- cbind(x1[, seq(from = i, to = (ncol(x1) - 1), by = ncol(y1))], 1)
    yy <- matrix(data = y1[, i], ncol = 1)
    phi <- solve(t(xx) %*% xx, t(xx) %*% yy)
    ee[, i] <- yy - (xx %*% phi)
  }
  somega <- (t(ee) %*% ee) / nrow(ee)

  v1 <- matrix(data = (1:nlags), nrow = nlags, ncol = 1)
  v1 <- v1^((-2) * lambda1)
  v2 <- matrix(data = diag(solve(diag(diag(somega)))), ncol = 1)
  v3 <- kronecker(v1, v2)
  v3 <- (lambda0^2) * rbind(v3, (lambda3^2))
  v3 <- 1 / v3
  pP_sig <- diag(x = c(v3), nrow = nrow(v3), ncol = nrow(v3))

  # set pR_sig to zero if not manually provided -> ie if long run restrictions are applied
  if (is.null(pR_sig)) {
    pR_sig <-
      array(data = 0,
            dim = c(((nlags * ncol(y)) + 1),
            ((nlags * ncol(y)) + 1),
            ncol(y)))
  }

  kappa1 <- matrix(data = kappa1_val, nrow = 1, ncol = ncol(y))

  set.seed(123456)
  par(cex.axis = 0.8, cex.main = 1, font.main = 1, family = "serif",
      mfrow = c(ncol(y), ncol(y)), mar = c(2, 2.2, 2, 1), las = 1)
  results <- 
    sub_func_BH_SBVAR_perso(y = y, nlags = nlags, pA = pA, pdetA = pdetA, pH = pH, pP = pP, pP_sig = pP_sig,
             pR_sig = pR_sig, kappa1 = kappa1, itr = itr,
             burn = burn, thin = thin, cri = cri, print_plots = print_plots)


  # Decrease kappa1_val if there is no convergence
  while (inherits(results, "error")) {
    print("error kappa1")
    kappa1_val <- kappa1_val - 0.1
    kappa1 <- matrix(data = kappa1_val, nrow = 1, ncol = ncol(y))
    results <- sub_func_BH_SBVAR_perso(y = y, nlags = nlags, pA = pA, pdetA = pdetA, pH = pH, pP = pP, pP_sig = pP_sig,
                            pR_sig = pR_sig, kappa1 = kappa1, itr = itr,
                            burn = burn, thin = thin, cri = cri, print_plots = print_plots)
  }

  
  # Estimate structural shocks for each draw
  df_shocks <-
    func_BHSBVAR_structural_shocks(
      BHSBVAR_estimation = results,
      shocknames = shocknames
    )

  df_shocks <-
    df_time |>
    bind_cols(df_shocks)
  
  if (!is.null(save_path_estimation)) {
    saveRDS(results, file = save_path_estimation)
  }
  if (!is.null(save_path_df_shocks)) {
    write_csv(df_shocks, file = save_path_df_shocks)
  }

  if (return == TRUE) {
    return(
      list(
        estimation = results,
        df_shocks = df_shocks
      )
    )
  }
}


























## func_BHSVAR_estimation2 <- function(df, variables, pA, lambda0 = 0.5, lambda1 = 1, lambda3 = 100,
##                                    pdetA = NULL, pH = NULL, pR_sig = NULL,
##                                    kappa1_val = 0.5, nlags = 4, itr = 200000, burn = 100000,
##                                    thin = 20, cri = 0.95,
##                                    metal_name, save_folder = NULL, return = TRUE
##                                    ) {
##   y_0 <-
##     df |>
##     filter(metal == metal_name) |>
##     select(year, all_of(variables)) |>
##     drop_na() |>
##     as.matrix()

  
##   # Remove the first columns that has to be the date variable
##   y <- y_0[,-1]
  
##   pP <- matrix(data = 0, nrow = ((nlags * ncol(pA)) + 1), ncol = ncol(pA))
##   pP[1:nrow(pA), 1:ncol(pA)] <-
##     diag(x = 1, nrow = nrow(pA), ncol = ncol(pA))
##   x1 <- 
##     matrix(data = NA, nrow = (nrow(y) - nlags), 
##            ncol = (ncol(y) * nlags))
##   for (k in 1:nlags) {
##     x1[, (ncol(y) * (k - 1) + 1):(ncol(y) * k)] <-
##       y[(nlags - k + 1):(nrow(y) - k),]
##   }
##   x1 <- cbind(x1, 1)
##   colnames(x1) <- 
##     c(paste(rep(colnames(y), nlags),
##             "_L",
##             sort(rep(seq(from = 1, to = nlags, by = 1), times = ncol(y)),
##                  decreasing = FALSE),
##             sep = ""),
##       "cons")
##   y1 <- y[(nlags + 1):nrow(y),]
##   ee <- matrix(data = NA, nrow = nrow(y1), ncol = ncol(y1))
##   for (i in 1:ncol(y1)) {
##     xx <- cbind(x1[, seq(from = i, to = (ncol(x1) - 1), by = ncol(y1))], 1)
##     yy <- matrix(data = y1[, i], ncol = 1)
##     phi <- solve(t(xx) %*% xx, t(xx) %*% yy)
##     ee[, i] <- yy - (xx %*% phi)
##   }
##   somega <- (t(ee) %*% ee) / nrow(ee)

##   v1 <- matrix(data = (1:nlags), nrow = nlags, ncol = 1)
##   v1 <- v1^((-2) * lambda1)
##   v2 <- matrix(data = diag(solve(diag(diag(somega)))), ncol = 1)
##   v3 <- kronecker(v1, v2)
##   v3 <- (lambda0^2) * rbind(v3, (lambda3^2))
##   v3 <- 1 / v3
##   pP_sig <- diag(x = c(v3), nrow = nrow(v3), ncol = nrow(v3))

##   # set pR_sig to zero if not manually provided -> ie if long run restrictions are applied
##   if (is.null(pR_sig)) {
##     pR_sig <-
##       array(data = 0,
##             dim = c(((nlags * ncol(y)) + 1),
##             ((nlags * ncol(y)) + 1),
##             ncol(y)))
##   }

##   kappa1 <- matrix(data = kappa1_val, nrow = 1, ncol = ncol(y))
##   set.seed(123456)
##   par(cex.axis = 0.8, cex.main = 1, font.main = 1, family = "serif",
##       mfrow = c(ncol(y), ncol(y)), mar = c(2, 2.2, 2, 1), las = 1)
##   results <- 
##     BH_SBVAR(y = y, nlags = nlags, pA = pA, pdetA = pdetA, pH = pH, pP = pP, pP_sig = pP_sig,
##              pR_sig = pR_sig, kappa1 = kappa1, itr = itr,
##              burn = burn, thin = thin, cri = cri)


##   if (!is.null(save_folder)) {
##     name_file <- glue("{metal_name}-BHSBVAR-estimation.RDS")
    
##     saveRDS(results, file = here(save_folder, name_file))
##   }

##   if (return == TRUE) {
##     return(results)
##   }
## }




## IRF_local <- function (results, h = 12, acc = TRUE, cri = 0.95) 
## {
##   test <- BHSBVAR:::BH_SBVAR_results_check(results = results)
##   if (test != "pass") {
##     stop(test)
##   }
##   if ((all(!is.numeric(h))) || (length(h) > 1)) {
##     stop("h: Should be a single number.")
##   }
##   if ((h != round(x = h, digits = 0)) | (h < 3)) {
##     stop("h: Should be a positive integer greater than 3.")
##   }
##   if ((all(!is.numeric(cri))) || (length(cri) > 1)) {
##     "cri: Should be a single number."
##   }
##   if ((cri > 1) | (cri < 0.5)) {
##     stop("cri: Should be a positive value between 1 and 0.5.")
##   }
##   if ((!is.logical(acc)) || (is.na(acc))) {
##     stop(paste("acc_irf: Must be logical 'TRUE' or 'FALSE'.", 
##                sep = ""))
##   }
##   varnames <- colnames(results$y)
##   ci <- (1 - ((1 - cri)/2))
##   nvar <- dim(results$A_chain[, , ])[2]
##   nlags <- results$nlags
##   nsli <- dim(results$A_chain[, , ])[3]
##   if ((!is.logical(acc)) || (is.na(acc))) {
##     stop(paste("acc: Must be logical 'TRUE' or 'FALSE'.", 
##                sep = ""))
##   }
##   irf <- irf_estimates_local(A_chain = results$A_chain[, , ], B_chain = results$B_chain[, 
##                                                                                   , ], nlags = nlags, h = h, acc = acc, ci = ci)
  
##   irf <- irf$IRF
  
##   print(irf[,2,2])
##   dimnames(irf) <- list(NULL, paste0("Res_", varnames, paste0("_Shk_", 
##                                                               varnames[c(sort(x = rep(x = c(1:nvar), times = nvar)))])), 
##                         paste0(c(((1 - ci) * 100), 50, (ci * 100)), "%"))
##   return(irf)
## }



## IRF_elas_local <- function(results, h = 12, acc = TRUE, cri = 0.95, var_name, var_shock_name) 
## {
##   test <- BHSBVAR:::BH_SBVAR_results_check(results = results)
##   if (test != "pass") {
##     stop(test)
##   }
##   if ((all(!is.numeric(h))) || (length(h) > 1)) {
##     stop("h: Should be a single number.")
##   }
##   if ((h != round(x = h, digits = 0)) | (h < 3)) {
##     stop("h: Should be a positive integer greater than 3.")
##   }
##   if ((all(!is.numeric(cri))) || (length(cri) > 1)) {
##     stop("cri: Should be a single number.") 
##   }
##   if ((cri > 1) | (cri < 0.5)) {
##     stop("cri: Should be a positive value between 1 and 0.5.")
##   }
##   if ((!is.logical(acc)) || (is.na(acc))) {
##     stop(paste("acc_irf: Must be logical 'TRUE' or 'FALSE'.", sep = ""))
##   }
  
##   varnames <- colnames(results$y)
##   ci <- (1 - ((1 - cri)/2))
##   nvar <- dim(results$A_chain[, , ])[2]
##   nlags <- results$nlags
##   nsli <- dim(results$A_chain[, , ])[3]
  
##   # 1. Calcul des IRF brutes via le C++
##   res_cpp <- irf_estimates_local(A_chain = results$A_chain[, , ], 
##                                  B_chain = results$B_chain[, , ], 
##                                  nlags = nlags, h = h, acc = acc, ci = ci)
  
##   # 2. Récupération de la chaîne (Dimension : Horizon x Couples x Iterations)
##   irf <- res_cpp$IRF_chain
  
##   # Nommage des dimensions pour s'y retrouver
##   dimnames(irf) <- list(
##     paste0("h", 0:h), # Noms des lignes (Horizons)
##     paste0("Res_", varnames, "_Shk_", varnames[c(sort(x = rep(x = c(1:nvar), times = nvar)))]), 
##     paste0("Iter_", 1:nsli)
##   )
  
##   # 3. Cibler les bonnes colonnes
##   name_irf_price_to_supply <- paste0("Res_", var_name, "_Shk_", var_shock_name)
##   name_irf_supply_to_supply <- paste0("Res_", var_shock_name, "_Shk_", var_shock_name)
  
##   # Sécurité : vérifier que les noms existent bien
##   if (!name_irf_price_to_supply %in% colnames(irf) | !name_irf_supply_to_supply %in% colnames(irf)) {
##     stop("Erreur : var_name ou var_shock_name ne correspondent pas aux variables du modèle.")
##   }
  
##   # 4. Extraire les matrices [Horizon x Iterations]
##   chain_num <- irf[, name_irf_price_to_supply, ] # Le prix
##   chain_den <- irf[, name_irf_supply_to_supply, ] # L'offre
  
##   # 5. La division (tirage par tirage, horizon par horizon)
##   ratio_chain <- chain_num / chain_den
  
##   # 6. Calcul de la médiane et de l'intervalle de confiance pour chaque horizon
##   # apply(..., 1, ...) applique la fonction quantile sur chaque ligne (chaque horizon)
##   quantiles_ratio <- apply(ratio_chain, 1, quantile, probs = c(1 - ci, 0.5, ci), na.rm = TRUE)
  
##   # 7. Remise en forme (apply renvoie [3 bornes x Horizons], on transpose pour avoir [Horizons x 3 bornes])
##   resultat_final <- t(quantiles_ratio)
  
##   # Nommage final des colonnes
##   colnames(resultat_final) <- paste0(c(((1 - ci) * 100), 50, (ci * 100)), "%")
  
##   return(resultat_final)
## }
