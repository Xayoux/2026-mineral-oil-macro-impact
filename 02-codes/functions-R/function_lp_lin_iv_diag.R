function_lp_lin_iv_diag <- function(endog_data, shock = NULL, cumul_mult = FALSE, instr = NULL,
                                    use_twosls = FALSE, instrum = NULL, lags_endog_lin = NULL,
                                    exog_data = NULL, lags_exog = NULL, contemp_data = NULL,
                                    lags_criterion = NaN, max_lags = NaN, trend = NULL, confint = NULL,
                                    use_nw = TRUE, nw_lag = NULL, nw_prewhite = FALSE, adjust_se = FALSE,
                                    hor = NULL, num_cores = 1) {

  ## # --- Fonction interne : diagnostic de la première étape (2SLS) ---
  ## compute_first_stage_diag <- function(xx, zz) {
  ##     xx <- as.matrix(xx)
  ##     zz <- as.matrix(zz)

  ##     # Détecter si une colonne de 1 (constante) est déjà en colonne 1
  ##     has_int_x <- isTRUE(all(xx[, 1] == 1))
  ##     has_int_z <- isTRUE(all(zz[, 1] == 1))

  ##     if (has_int_x) {
  ##         shock_fs <- xx[, 2]
  ##         controls_fs <- xx[, -c(1, 2), drop = FALSE]
  ##     } else {
  ##         shock_fs <- xx[, 1]
  ##         controls_fs <- xx[, -1, drop = FALSE]
  ##     }

  ##     zz_fs <- if (has_int_z) zz[, -1, drop = FALSE] else zz

  ##     # Première étape complète : shock ~ 1 + instrum + contrôles
  ##     fs_full <- stats::lm(shock_fs ~ zz_fs)
  ##     fs_sum  <- summary(fs_full)

  ##     # Modèle restreint (sans les instruments externes) : shock ~ 1 + contrôles
  ##     if (ncol(controls_fs) > 0) {
  ##         fs_restr <- stats::lm(shock_fs ~ controls_fs)
  ##     } else {
  ##         fs_restr <- stats::lm(shock_fs ~ 1)
  ##     }

  ##     # Test F partiel (test de faiblesse des instruments exclus)
  ##     fs_anova       <- stats::anova(fs_restr, fs_full)
  ##     partial_f      <- fs_anova$F[2]
  ##     partial_f_pval <- fs_anova[["Pr(>F)"]][2]
  ##     df1            <- fs_anova$Df[2]
  ##     df2            <- fs_anova$Res.Df[2]

  ##     # R² partiel des instruments exclus
  ##     rss_restr  <- sum(stats::residuals(fs_restr)^2)
  ##     rss_full   <- sum(stats::residuals(fs_full)^2)
  ##     partial_r2 <- (rss_restr - rss_full) / rss_restr

  ##     # Statistiques globales de la première étape
  ##     f_glob <- unname(fs_sum$fstatistic["value"])
  ##     f_glob_pval <- unname(stats::pf(
  ##         fs_sum$fstatistic["value"],
  ##         fs_sum$fstatistic["numdf"],
  ##         fs_sum$fstatistic["dendf"],
  ##         lower.tail = FALSE
  ##     ))

  ##     stats_table <- data.frame(
  ##         Partial_F      = partial_f,
  ##         Partial_F_pval = partial_f_pval,
  ##         Partial_R2     = partial_r2,
  ##         df1            = df1,
  ##         df2            = df2,
  ##         Global_R2      = fs_sum$r.squared,
  ##         Global_Adj_R2  = fs_sum$adj.r.squared,
  ##         Global_F       = f_glob,
  ##         Global_F_pval  = f_glob_pval,
  ##         N_obs          = stats::nobs(fs_full)
  ##     )

  ##     list(
  ##         stats        = stats_table,
  ##         coefficients = fs_sum$coefficients,
  ##         summary      = fs_sum
  ##     )
  ## }
  compute_first_stage_diag <- function(xx, zz, lag_nw = NULL, prewhite = FALSE) {
    xx <- as.matrix(xx)
    zz <- as.matrix(zz)

    # Détecter si une colonne de 1 (constante) est déjà en colonne 1
    has_int_x <- isTRUE(all(xx[, 1] == 1))
    has_int_z <- isTRUE(all(zz[, 1] == 1))

    if (has_int_x) {
      shock_fs    <- xx[, 2]
      controls_fs <- xx[, -c(1, 2), drop = FALSE]
    } else {
      shock_fs    <- xx[, 1]
      controls_fs <- xx[, -1, drop = FALSE]
    }

    zz_fs <- if (has_int_z) zz[, -1, drop = FALSE] else zz

    # 1. Première étape complète : shock ~ 1 + instrum + contrôles
    fs_full <- stats::lm(shock_fs ~ zz_fs)
    fs_sum  <- summary(fs_full)

    # 2. Modèle restreint (sans les instruments externes) : shock ~ 1 + contrôles
    if (ncol(controls_fs) > 0) {
      fs_restr <- stats::lm(shock_fs ~ controls_fs)
    } else {
      fs_restr <- stats::lm(shock_fs ~ 1)
    }

    # --- Test F partiel MCO classique (non robuste) ---
    fs_anova       <- stats::anova(fs_restr, fs_full)
    partial_f      <- fs_anova$F[2]
    partial_f_pval <- fs_anova[["Pr(>F)"]][2]
    df1            <- fs_anova$Df[2]
    df2            <- fs_anova$Res.Df[2]

    # R² partiel des instruments exclus
    rss_restr  <- sum(stats::residuals(fs_restr)^2)
    rss_full   <- sum(stats::residuals(fs_full)^2)
    partial_r2 <- (rss_restr - rss_full) / rss_restr

    # --- Test F partiel robuste HAC (Newey-West) ---
    # Identifier les colonnes de zz_fs correspondant aux instruments exclus
    # (résidu non nul après projection sur [1, controls_fs])
    X_ctrl <- if (ncol(controls_fs) > 0) {
      cbind(1, controls_fs)
    } else {
      matrix(1, nrow = nrow(zz_fs), ncol = 1)
    }
    resid_z      <- qr.resid(qr(X_ctrl), zz_fs)
    excl_col_idx <- which(apply(abs(resid_z), 2, max) > 1e-8)

    partial_f_hac      <- NA_real_
    partial_f_hac_pval <- NA_real_
    coef_hac_table     <- NULL

    if (requireNamespace("sandwich", quietly = TRUE)) {
      V_hac <- sandwich::NeweyWest(
        fs_full,
        lag      = lag_nw,     # NULL = sélection automatique Newey-West (1994)
        prewhite = prewhite,
        adjust   = TRUE        # correction petits échantillons
      )

      coef_all   <- stats::coef(fs_full)
      excl_names <- names(coef_all)[excl_col_idx + 1]
      excl_names <- excl_names[!is.na(coef_all[excl_names])]
      excl_names <- intersect(excl_names, colnames(V_hac))

      q <- length(excl_names)
      if (q > 0) {
        beta_excl <- coef_all[excl_names]
        V_excl    <- V_hac[excl_names, excl_names, drop = FALSE]

        partial_f_hac <- as.numeric(
          t(beta_excl) %*% solve(V_excl, beta_excl) / q
        )
        partial_f_hac_pval <- stats::pf(
          partial_f_hac,
          df1        = q,
          df2        = fs_full$df.residual,
          lower.tail = FALSE
        )
      }

      # Tableau des coefficients avec écarts-types HAC
      valid_names <- intersect(names(coef_all)[!is.na(coef_all)], colnames(V_hac))
      est_hac     <- coef_all[valid_names]
      se_hac      <- sqrt(diag(V_hac)[valid_names])
      t_hac       <- est_hac / se_hac
      p_hac       <- 2 * stats::pt(abs(t_hac), df = fs_full$df.residual, lower.tail = FALSE)

      coef_hac_table <- cbind(
        Estimate         = est_hac,
        `HAC Std. Error` = se_hac,
        `t value`        = t_hac,
        `Pr(>|t|)`       = p_hac
      )
    } else {
      warning("Package 'sandwich' requis pour le F partiel HAC (installez-le avec install.packages('sandwich')).")
    }

    # Statistiques globales de la première étape
    f_glob <- unname(fs_sum$fstatistic["value"])
    f_glob_pval <- unname(stats::pf(
      fs_sum$fstatistic["value"],
      fs_sum$fstatistic["numdf"],
      fs_sum$fstatistic["dendf"],
      lower.tail = FALSE
    ))

    stats_table <- data.frame(
      Partial_F_HAC      = partial_f_hac,
      Partial_F_HAC_pval = partial_f_hac_pval,
      Partial_F_OLS      = partial_f,
      Partial_F_OLS_pval = partial_f_pval,
      Partial_R2         = partial_r2,
      df1                = df1,
      df2                = df2,
      Global_R2          = fs_sum$r.squared,
      Global_Adj_R2      = fs_sum$adj.r.squared,
      Global_F           = f_glob,
      Global_F_pval      = f_glob_pval,
      N_obs              = stats::nobs(fs_full)
    )

    list(
      stats            = stats_table,
      coefficients_hac = coef_hac_table,
      coefficients_ols = fs_sum$coefficients,
      summary          = fs_sum
    )
  }

  # --- Vérifications des entrées (identiques à lp_lin_iv) ---
  if (!is.null(instr)) {
    shock <- instr
    warning("'instr' is a deprecated input name. Use 'shock' instead.")
  }
  if (isTRUE(cumul_mult) & is.character(lags_criterion)) {
    stop("The option cumul_mult = TRUE only works for a fixed number of lags.")
  }
  if (!(is.data.frame(endog_data))) {
    stop("The data has to be a data.frame().")
  }
  if (is.nan(lags_endog_lin) & !is.character(lags_criterion)) {
    stop("\"lags_endog_lin\" can only be NaN if a lag length criterion is given.")
  }
  if (is.null(shock)) {
    stop("You have to provide an instrument to shock with.")
  }
  if (!is.data.frame(shock)) {
    stop("The instrument has to be given as a data.frame().")
  }
  if (!is.null(exog_data) & !is.data.frame(exog_data)) {
    stop("Exogenous data has to be given as a data.frame().")
  }
  if (!is.null(exog_data) & is.null(lags_exog)) {
    stop("Please provide a lag length for the exogenous data.")
  }
  if (is.null(lags_criterion)) {
    stop("\"lags_criterion\" has to be NaN or a character, specifying the lag length criterion.")
  }
  if (is.null(trend)) {
    stop("Please specify whether and which type of trend to include.")
  }
  if (is.null(confint)) {
    stop("Please specify a value for the width of the confidence bands.")
  }
  if (is.null(hor)) {
    stop("Please specify the number of horizons.")
  }
  if (!(is.nan(lags_criterion) | lags_criterion == "AICc" |
          lags_criterion == "AIC" | lags_criterion == "BIC")) {
    stop("Possible lag length criteria are AICc, AIC or BIC. NaN if lag length is specified.")
  }
  if ((is.character(lags_criterion)) & (!is.na(lags_endog_lin))) {
    stop("You can not provide a lag criterion (AICc, AIC or BIC) and a fixed number of lags.\n         Please set lags_endog_lin to NaN if you want to use a lag length criterion.")
  }
  if (!(hor > 0) | is.nan(hor) | !(hor %% 1 == 0)) {
    stop("The number of horizons has to be an integer and > 0.")
  }
  if (!(trend %in% c(0, 1, 2))) {
    stop("For trend please enter 0 = no trend, 1 = trend, 2 = trend and quadratic trend.")
  }
  if (!(confint >= 0)) {
    stop("The width of the confidence bands has to be >=0.")
  }
  if (isTRUE(use_twosls) & is.null(instrum)) {
    stop("Please specify at least one instrument to use for 2SLS.")
  }
  if (!is.null(lags_exog)) {
    if (lags_exog < 1) {
      stop("'lags_exog' cannot be 0 or negative. If you want to include exogenous data with contemporaneous impact use 'contemp_data'.")
    }
  }

  specs <- list()
  specs$shock          <- shock
  specs$cumul_mult     <- cumul_mult
  specs$use_twosls     <- use_twosls
  specs$instrum        <- instrum
  specs$lags_endog_lin <- lags_endog_lin
  specs$exog_data      <- exog_data
  specs$lags_exog      <- lags_exog
  specs$contemp_data   <- contemp_data
  specs$lags_criterion <- lags_criterion
  specs$max_lags       <- max_lags
  specs$trend          <- trend
  specs$confint        <- confint
  specs$hor            <- hor
  specs$use_nw         <- use_nw
  specs$nw_prewhite    <- nw_prewhite
  specs$adjust_se      <- adjust_se
  specs$nw_lag         <- nw_lag
  specs$model_type     <- 1
  specs$starts         <- 1
  specs$ends           <- dim(endog_data)[1]
  specs$column_names   <- names(endog_data)
  specs$endog          <- ncol(endog_data)

  data_lin <- lpirfs::create_lin_data(specs, endog_data)
  y_lin <- data_lin[[1]]
  x_lin <- data_lin[[2]]
  z_lin <- data_lin[[3]]

  specs$y_lin <- y_lin
  specs$x_lin <- x_lin
  specs$z_lin <- z_lin

  irf_mean     <- matrix(NaN, 1, specs$hor)
  irf_low      <- irf_mean
  irf_up       <- irf_mean
  irf_lin_mean <- matrix(NaN, nrow = specs$endog, ncol = specs$hor)
  irf_lin_low  <- irf_lin_mean
  irf_lin_up   <- irf_lin_mean

  diagnost_ols_each_h <- matrix(NaN, specs$hor, 4)
  rownames(diagnost_ols_each_h) <- paste("h", 1:specs$hor, sep = " ")
  colnames(diagnost_ols_each_h) <- c("R-sqrd.", "Adj. R-sqrd.", "F-stat", " p-value")

  if (is.null(num_cores)) {
    num_cores <- min(specs$endog, parallel::detectCores() - 1)
  }

  cl <- parallel::makeCluster(num_cores)
  doParallel::registerDoParallel(cl)
  on.exit(parallel::stopCluster(cl), add = TRUE)

  first_stage_h1_list <- NULL

  if (is.nan(specs$lags_criterion) == TRUE) {
    lin_irfs <- foreach::foreach(
      s = 1:specs$endog,
      .packages = c("lpirfs", "dplyr", "stats", "sandwich")
    ) %dopar% {
      first_stage_h1 <- NULL

      for (h in 1:(specs$hor)) {
        if (isTRUE(specs$cumul_mult)) {
          if (isTRUE(specs$use_twosls)) {
            yy <- dplyr::lead(y_lin, (h - 1)) - dplyr::lag(y_lin, 1)
            na_index <- unname(which(is.na(yy[, 1])))
            yy_xx <- cbind(yy, x_lin) %>% stats::na.omit()
            yy <- yy_xx[, 1:(dim(y_lin)[2])]
            xx <- yy_xx[, (dim(y_lin)[2] + 1):dim(yy_xx)[2]]
            zz <- specs$z_lin[(na_index + 1):(dim(z_lin)[1] - h + 1), ] %>% as.matrix()
          } else {
            yy <- dplyr::lead(y_lin, (h - 1)) - dplyr::lag(y_lin, 1)
            yy_xx <- cbind(yy, x_lin) %>% stats::na.omit()
            yy <- yy_xx[, 1:(dim(y_lin)[2])]
            xx <- yy_xx[, (dim(y_lin)[2] + 1):dim(yy_xx)[2]]
          }
        } else {
          yy <- y_lin[h:dim(y_lin)[1], ]
          xx <- x_lin[1:(dim(x_lin)[1] - h + 1), ]
        }

        if (!is.matrix(xx)) xx <- as.matrix(xx)
        if (!is.matrix(yy)) yy <- matrix(yy)

        lag_nw <- if (is.null(nw_lag)) h else nw_lag

        if (specs$use_twosls == FALSE) {
          get_ols_vals <- lpirfs::get_std_err(yy, xx, lag_nw, s, specs)
          std_err <- get_ols_vals[[1]]
          b       <- get_ols_vals[[2]]
          get_diagnost <- lpirfs::ols_diagnost(yy[, s], xx)
        } else {
          if (!isTRUE(specs$cumul_mult)) {
            zz <- specs$z_lin[1:(dim(z_lin)[1] - h + 1), ] %>% as.matrix()
          }

          # Calcul du diagnostic de première étape uniquement pour h = 1
          if (h == 1) {
            first_stage_h1 <-
              compute_first_stage_diag(
                xx, zz,
                lag_nw   = specs$nw_lag,
                prewhite = specs$nw_prewhite
              )
          }

          get_tsls_vals <- lpirfs::get_std_err_tsls(yy, xx, lag_nw, s, zz, specs)
          b       <- get_tsls_vals[[2]]
          std_err <- get_tsls_vals[[1]]
          get_diagnost <- lpirfs::ols_diagnost(yy[, s], xx)
        }

        diagnost_ols_each_h[h, 1] <- get_diagnost[[3]]
        diagnost_ols_each_h[h, 2] <- get_diagnost[[4]]
        diagnost_ols_each_h[h, 3] <- get_diagnost[[5]]
        diagnost_ols_each_h[h, 4] <- stats::pf(
          get_diagnost[[5]], get_diagnost[[6]], get_diagnost[[7]], lower.tail = FALSE
        )

        irf_mean[1, h] <- b[2]
        irf_low[1, h]  <- b[2] - std_err[2]
        irf_up[1, h]   <- b[2] + std_err[2]
      }
      return(list(irf_mean, irf_low, irf_up, diagnost_ols_each_h, first_stage_h1))
    }

    diagnostic_list <- list()
    if (isTRUE(specs$use_twosls)) first_stage_h1_list <- list()

    for (i in 1:specs$endog) {
      irf_lin_mean[i, ]    <- as.matrix(do.call(rbind, lin_irfs[[i]][1]))
      irf_lin_low[i, ]     <- as.matrix(do.call(rbind, lin_irfs[[i]][2]))
      irf_lin_up[i, ]      <- as.matrix(do.call(rbind, lin_irfs[[i]][3]))
      diagnostic_list[[i]] <- lin_irfs[[i]][[4]]
      if (isTRUE(specs$use_twosls)) {
        first_stage_h1_list[[i]] <- lin_irfs[[i]][[5]]
      }
    }
    names(diagnostic_list) <- paste("Endog. Variable:", specs$column_names, sep = " ")
    if (isTRUE(specs$use_twosls)) {
      names(first_stage_h1_list) <- paste("Endog. Variable:", specs$column_names, sep = " ")
    }

  } else {
    lag_crit <- switch(specs$lags_criterion, AICc = 1, AIC = 2, BIC = 3)
    chosen_lags   <- list()
    chosen_lags_h <- matrix(NaN, specs$hor, 1)

    lin_irfs <- foreach::foreach(
      s = 1:specs$endog,
      .packages = c("lpirfs", "stats", "sandwich")
    ) %dopar% {
      first_stage_h1 <- NULL

      for (h in 1:specs$hor) {
        lag_nw <- if (is.null(nw_lag)) h else nw_lag
        n_obs <- nrow(y_lin[[1]]) - h + 1
        val_criterion <- lpirfs::get_vals_lagcrit(
          y_lin, x_lin, lag_crit, lag_nw, s, specs$max_lags, n_obs
        )
        lag_choice <- which.min(val_criterion)

        yy <- y_lin[[lag_choice]][, s]
        yy <- yy[h:length(yy)]
        xx <- x_lin[[lag_choice]]
        xx <- xx[1:(dim(xx)[1] - h + 1), , drop = FALSE]

        if (specs$use_twosls == FALSE) {
          get_ols_vals <- lpirfs::get_std_err(yy, xx, lag_nw, 1, specs)
          std_err <- get_ols_vals[[1]]
          b       <- get_ols_vals[[2]]
        } else {
          zz <- z_lin[[lag_choice]]
          zz <- zz[1:(dim(zz)[1] - h + 1), , drop = FALSE]

          # Calcul du diagnostic de première étape uniquement pour h = 1
          if (h == 1) {
            first_stage_h1 <-
              compute_first_stage_diag(
                xx, zz,
                lag_nw   = specs$nw_lag,
                prewhite = specs$nw_prewhite
              )
          }

          get_tsls_vals <- lpirfs::get_std_err_tsls(yy, xx, lag_nw, 1, zz, specs)
          b       <- get_tsls_vals[[2]]
          std_err <- get_tsls_vals[[1]]
        }

        get_diagnost <- lpirfs::ols_diagnost(yy, xx)
        diagnost_ols_each_h[h, 1] <- get_diagnost[[3]]
        diagnost_ols_each_h[h, 2] <- get_diagnost[[4]]
        diagnost_ols_each_h[h, 3] <- get_diagnost[[5]]
        diagnost_ols_each_h[h, 4] <- stats::pf(
          get_diagnost[[5]], get_diagnost[[6]], get_diagnost[[7]], lower.tail = FALSE
        )
        chosen_lags_h[h, 1] <- lag_choice

        irf_mean[1, h] <- b[2]
        irf_low[1, h]  <- b[2] - std_err[2]
        irf_up[1, h]   <- b[2] + std_err[2]
      }
      return(list(irf_mean, irf_low, irf_up, diagnost_ols_each_h, chosen_lags_h, first_stage_h1))
    }

    diagnostic_list <- list()
    if (isTRUE(specs$use_twosls)) first_stage_h1_list <- list()

    for (i in 1:specs$endog) {
      irf_lin_mean[i, ]    <- as.matrix(do.call(rbind, lin_irfs[[i]][1]))
      irf_lin_low[i, ]     <- as.matrix(do.call(rbind, lin_irfs[[i]][2]))
      irf_lin_up[i, ]      <- as.matrix(do.call(rbind, lin_irfs[[i]][3]))
      diagnostic_list[[i]] <- lin_irfs[[i]][[4]]
      chosen_lags[[i]]     <- lin_irfs[[i]][[5]]
      if (isTRUE(specs$use_twosls)) {
        first_stage_h1_list[[i]] <- lin_irfs[[i]][[6]]
      }
    }
    names(diagnostic_list) <- paste("Endog. Variable:", specs$column_names, sep = " ")
    names(chosen_lags)     <- paste("Endog. Variable:", specs$column_names, sep = " ")
    if (isTRUE(specs$use_twosls)) {
      names(first_stage_h1_list) <- paste("Endog. Variable:", specs$column_names, sep = " ")
    }
    specs$chosen_lags <- chosen_lags
  }

  result <- list(
    irf_lin_mean    = irf_lin_mean,
    irf_lin_low     = irf_lin_low,
    irf_lin_up      = irf_lin_up,
    diagnostic_list = diagnostic_list,
    first_stage_h1  = first_stage_h1_list,
    specs           = specs
  )
  class(result) <- "lpirfs_lin_iv_obj"
  return(result)
}
