# Setup ---------------------------------------------------------------------
source(here::here("02-codes", "utils", "setup.R"))

# SVAR 4 variables as Baumeister2019 ----------------------------------------
## Priors analysis for det(A) ----------------------------------------------
# Simulate the determinant of the A matrix
# det(A) = 1 - (β_p * γ_y) - (α_y * β_q) - (α_y * β_p * γ_q) - (α_p * β_q * γ_y) - (α_p * γ_q)
n_sim <- 100000 # Number of draws
degree_freedom <- 3 # Degree of freedom for Student distribution of matrix A parameters

# Draw for each coef given the mean and optimal sigma found
alpha_qp <- func_draw_trunc_student(n_sim, 0.33, 0.296, degree_freedom, "positive", lambda = 0, seed = 23456)
alpha_yp <- func_draw_trunc_student(n_sim, 0, 0.171, degree_freedom, "negative", lambda = 0, seed = 23456)

beta_qy  <- func_draw_trunc_student(n_sim,  0, 0.314, degree_freedom, "positive", lambda = 0, seed = 23456)
beta_qp  <- func_draw_trunc_student(n_sim,  0, 0.314, degree_freedom, "negative", lambda = 0, seed = 23456)
beta_qi  <- func_draw_trunc_student(n_sim,  0, 0.314, degree_freedom, "none", lambda = 0, seed = 23456)

phi_1  <- func_draw_trunc_student(n_sim,  0, 0.314, degree_freedom, "none", lambda = 0, seed = 23456)
phi_2  <- func_draw_trunc_student(n_sim,  0, 0.314, degree_freedom, "none", lambda = 0, seed = 23456)
phi_3  <- func_draw_trunc_student(n_sim,  0, 0.314, degree_freedom, "none", lambda = 0, seed = 23456)


# Compute the det(A) for each draw
det_A <- alpha_qp - beta_qp - (alpha_yp * beta_qy) -
  (alpha_qp * beta_qi * phi_1) - (alpha_yp * beta_qi * phi_2) -
  (beta_qi * phi_3)

# Key statistics
# Percentage of observations below 0
pct_negatif <- mean(det_A <= 0) * 100
# Percentage of observation greater than 0
pct_sup1 <- mean(det_A > 1) * 100
mediane_det <- median(det_A)
mean_det <- mean(det_A)
sd_det <- sd(det_A)


{cat("=========================================\n")
  cat("Analyse empiric det(A)\n")
  cat("=========================================\n")
  cat("Median of det(A) :", round(mediane_det, 4), "\n")
  cat("Mean of det(A) :", round(mean_det, 4), "\n")
  cat("sd of det(A) :", round(sd_det, 4), "\n")
  cat("Percentage det(A) <= 0 :", round(pct_negatif, 4), "%\n")
  cat("Percentage det(A) > 1 :", round(pct_sup1, 4), "%\n")
  cat("-----------------------------------------\n")}


# remove extreme values of the graph
q_bas <- quantile(det_A, 0.01)
q_haut <- quantile(det_A, 0.99)

# Graph of the emprical distribution
det_A |>
  tibble() |>
  ggplot(aes(x = det_A)) +
  geom_histogram(aes(y = after_stat(density)), bins = 100000, fill = "cornflowerblue") +
  geom_vline(xintercept = 0, color = "red", linewidth = 1.2) +
  geom_vline(xintercept = 1, color = "red", linewidth = 1.2)+
  geom_vline(xintercept = mean_det, color = "black", linetype = "dashed") +
  coord_cartesian(xlim = c(min(q_bas, -0.2), max(q_haut, 2))) +
  labs(
    title = "Distribution of det(A)",
    subtitle = paste("Based on", format(n_sim, scientific = FALSE), 
                     "draws | det(A) <= 0 :", round(pct_negatif, 2), "%",
                     "draws | det(A) > 1 :", round(pct_sup1, 2), "%"),
    x = "det(A)",
    y = "Density"
  )

## ggsave(
##   here(path_output_graphs_priors_folder, "empirical-det-A-from-priors.png"),
##   width = 15,
##   height = 10
## )

# Find lambda and sigma to use for det(A) with fixed mu and df
param_distrib_det_A <-
  func_solve_det_A_lambda_sigma(
    p1 = 0.5082, 
    sigma1 = 3.3351,
    degree_freedom = 3,
    target_p_inf_0 = 0.1102, 
    target_p_sup_1 = 0.22566,
    print_output = TRUE,
    return_output = TRUE
  )

# Graphically represent the Student ditribution for det(A) prior
func_graph_st_distrib(
  restriction_type = "none",
  mu = param_distrib_det_A$mu,
  degree_freedom = param_distrib_det_A$degree_freedom,
  sigma = param_distrib_det_A$sigma,
  lambda = param_distrib_det_A$lambda1,
  threshold = 0,
  print_output = FALSE,
  return_output = TRUE
) +
  labs(
    title = "Density prior det(A)"
  )

## ggsave(
##   here(path_output_graphs_priors_folder, "det-A-priors-hypothesis.png"),
##   width = 15,
##   height = 10
## )





## Estimation --------------------------------------------------------------
{pA <- array(data = NA, dim = c(4, 4, 8))
pA[, , 1] <- 
  c(
    NA, NA, 0, NA, 
    NA, NA, 0, NA, 
    NA, 0, 0, 0,
    0, 0, 0, NA
)
pA[, , 2] <- 
  c(
    NA, NA, -1, NA,
    NA, NA, 1, NA, 
    NA, -1, 1, NA,
    NA, NA, NA, NA  # No pior on the sign of the response for delta_stocks
  )
pA[, , 3] <- 
  c(
    1, 0, -0.33, 0, 
    0, 1, 0, 0, 
    1, 0, 0, 0,
    0, 0, 0, 0
  )
pA[, , 4] <- 
  c(
    NA, NA, 0.296, NA,
    NA, NA, 0.171, NA,
    NA, 0.314, 0.314, 0.314,
    0.314, 0.314, 0.314, NA
  )
pA[, , 5] <- 
  c(
    NA, NA, 3, NA,
    NA, NA, 3, NA,
    NA, 3, 3, 3,
    3, 3, 3, NA
  )
pA[, , 6] <- 
  c(
    NA, NA, NA, NA,
    NA, NA, NA, NA,
    NA, NA, NA, NA,
    NA, NA, NA, NA
  )
pA[, , 7] <- c(NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA)
pA[, , 8] <-
  c(
    NA, NA, 0.5, NA,
    NA, NA, 0.5, NA,
    NA, 0.5, 0.5, 0.5,
    0.5, 0.5, 0.5, NA
  )
}# sd = 0.314 5% ; 0.171 1%


# Priors for det(A)
{pdetA <- array(data = NA, dim = c(1, 1, 6))
pdetA[1,1,1] <- 1
pdetA[1,1,2] <- NA
pdetA[1,1,3] <- 0.5082
pdetA[1,1,4] <- 0.423
pdetA[1,1,5] <- 3
pdetA[1,1,6] <- 0.242}


{pH <- array(data = NA, dim = c(4, 4, 6))
pH[, , 1] <- 
  c(
    0, 0, NA, NA,
    0, 0, NA, NA,
    0, 0, NA, NA,
    NA, NA, NA, NA
  )
pH[, , 2] <- 
  c(
    1, 1, NA, NA,
    1, 1, NA, NA,
    -1, 1, NA, NA,
    NA, NA, NA, NA
  )
pH[, , 3] <- 
  c(
    0, 0, NA, NA,
    0, 0, NA, NA,
    0, 0, NA, NA,
    NA, NA, NA, NA
  )
pH[, , 4] <- 
  c(
    0.611, 0.611, NA, NA,
    0.611, 0.611, NA, NA,
    0.611, 0.611, NA, NA,
    NA, NA, NA, NA
  )
pH[, , 5] <- 
  c(
    3, 3, NA, NA,
    3, 3, NA, NA,
    3, 0.6113, NA, NA,
    NA, NA, NA, NA
  )
pH[, , 6] <- c(NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA)
}




tictoc::tic()
a <-
  func_BHSVAR_estimation(
    df = df_global_data,
    variables = c(
      "copper_production_sa_log_diff",
      "world_industrial_production_sa_log_diff",
      "LCPCASH_sa_log_diff",
      "LCPWARE_delta_sa"
    ),
    pA = pA,
    pdetA = NULL,
    pH = NULL,
    lambda0 = 0.5,
    lambda1 = 1,
    lambda3 = 100,
    kappa1_val = 2, #0.5
    nlags = 4,
    itr = 300000,
    burn = 200000,
    thin = 20,
    save_folder = NULL,
    return = TRUE,
    print_plots = TRUE
  )
tictoc::toc()


tictoc::tic()
b <-
  func_BHSVAR_estimation(
    df = df_global_data,
    variables = c(
      "copper_production_sa_log_diff",
      "world_industrial_production_sa_log_diff",
      "LCPCASH_sa_log_diff",
      "LCPWARE_delta_sa"
    ),
    pA = pA,
    pdetA = pdetA,
    pH = pH,
    lambda0 = 0.5,
    lambda1 = 1,
    lambda3 = 100,
    kappa1_val = 2, #0.5
    nlags = 4,
    itr = 1000,
    burn = 100,
    thin = 1,
    save_folder = NULL,
    return = TRUE,
    print_plots = TRUE
  )
tictoc::toc()


tictoc::tic()
c <-
  func_BHSVAR_estimation(
    df = df_global_data,
    variables = c(
      "copper_production_sa_log_diff",
      "world_industrial_production_sa_log_diff",
      "LCPCASH_sa_log_diff",
      "LCPWARE_delta_sa"
    ),
    pA = pA,
    pdetA = pdetA,
    pH = pH,
    lambda0 = 0.5,
    lambda1 = 1,
    lambda3 = 100,
    kappa1_val = 2, #0.5
    nlags = 4,
    itr = 50000,
    burn = 10000,
    thin = 20,
    save_folder = NULL,
    return = TRUE,
    print_plots = TRUE
  )
tictoc::toc()

df_global_data |>
  select(all_of(c("time",
      "copper_production_sa_log_diff",
      "world_industrial_production_sa_log_diff",
      "LCPCASH_sa_log_diff",
      "LCPWARE_delta_sa"
  ))) |>
  drop_na()

# SVAR 4 variables classic --------------------------------------------------
## Estimation --------------------------------------------------------------
{pA <- array(data = NA, dim = c(4, 4, 8))
pA[, , 1] <- 
  c(
    NA, 0, 0, 0,
    0, NA, 0, 0,
    0, 0, NA, 0,
    0, 0, 0, NA
)
pA[, , 2] <- 
  c(
    NA, -1, -1, NA,
    -1, NA, 1, NA,
    1, -1, NA, NA,
    NA, NA, NA, NA
  )
pA[, , 3] <- 
  c(
    1, 0, -0.33, 0,
    0, 1, 0, 0,
    0.631, 0, 1, 0,
    0, 0, 0, 1
  )
pA[, , 4] <- 
  c(
    NA, 0.171, 0.296, 0.314,
    0.171, NA, 0.171, 0.314,
    0.221, 0.314, NA, 0.314,
    0.314, 0.314, 0.314, NA
  )
pA[, , 5] <- 
  c(
    NA, 3, 3, 3,
    3, NA, 3, 3,
    3, 3, NA, 3,
    3, 3, 3, NA
  )
pA[, , 6] <- 
  c(
    NA, NA, NA, NA,
    NA, NA, NA, NA,
    NA, NA, NA, NA,
    NA, NA, NA, NA
  )
pA[, , 7] <- c(NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA)
pA[, , 8] <-
  c(
    NA, 0.5, 0.5, 0.5,
    0.5, NA, 0.5, 0.5,
    0.5, 0.5, NA, 0.5,
    0.5, 0.5, 0.5, NA
  )
}



tictoc::tic()
a <-
  func_BHSVAR_estimation(
    df = df_global_data,
    variables = c(
      "copper_production_sa_log_diff",
      "world_industrial_production_sa_log_diff",
      "LCPCASH_sa_log_diff",
      "LCPWARE_delta_sa"
    ),
    pA = pA,
    pdetA = NULL,
    pH = NULL,
    lambda0 = 0.5,
    lambda1 = 1,
    lambda3 = 100,
    kappa1_val = 0.1, #0.5
    nlags = 4,
    itr = 300000,
    burn = 200000,
    thin = 1,
    save_folder = NULL,
    return = TRUE,
    print_plots = TRUE
  )
tictoc::toc()

# SVAR 3 variables ----------------------------------------------------------
{pA <- array(data = NA, dim = c(3, 3, 8))
pA[, , 1] <- 
  c(
    NA, 0, 0, 
    0, NA, 0, 
    0, 0, NA
)
pA[, , 2] <- 
  c(
    NA, -1, -1,
    -1, NA, 1,
    1, -1, NA
  )
pA[, , 3] <- 
  c(
    1, 0, -0.33, 
    0, 1, 0, 
    0.631, 0, 1
  )
pA[, , 4] <- 
  c(
    NA, 0.171, 0.296, 
    0.171, NA, 0.171, 
    0.221, 0.314, NA
  )
pA[, , 5] <- 
  c(
    NA, 3, 3, 
    3, NA, 3, 
    3, 3, NA
  )
pA[, , 6] <- 
  c(
    NA, NA, NA, 
    NA, NA, NA, 
    NA, NA, NA
  )
pA[, , 7] <- c(NA, NA, NA, NA, NA, NA, NA, NA, NA)
pA[, , 8] <- c(NA, 0.5, 0.5, 0.5, NA, 0.5, 0.5, 0.5, NA)}


# Priors for det(A)
{pdetA <- array(data = NA, dim = c(1, 1, 6))
pdetA[1,1,1] <- 1
pdetA[1,1,2] <- NA
pdetA[1,1,3] <- 0.7145
pdetA[1,1,4] <- 0.0882
pdetA[1,1,5] <- 3
pdetA[1,1,6] <- -1.8097}


# Priors for A^-1
{pH <- array(data = NA, dim = c(3, 3, 6))
pH[, , 1] <- 
  c(
    NA, NA, 0, 
    NA, NA, 0, 
    0, 0, 0
  )
pH[, , 2] <- 
  c(
    NA, NA, 1, 
    NA, NA, -1, 
    -1, 1, 1
  )
pH[, , 3] <- 
  c(
    NA, NA, 0, 
    NA, NA, 0, 
    0, 0, 0
  )
pH[, , 4] <- 
  c(
    NA, NA, 0.611, 
    NA, NA, 0.611, 
    0.611, 0.611, 0.611
  )
pH[, , 5] <- 
  c(
    NA, NA, 3, 
    NA, NA, 3, 
    3, 3, 3
  )
pH[, , 6] <- c(NA, NA, NA, NA, NA, NA, NA, NA, NA)
}

a_3var <-
  func_BHSVAR_estimation(
    df = df_global_data,
    variables = c(
      "copper_production_sa_log_diff",
      "world_industrial_production_sa_log_diff",
      "LCPCASH_sa_log_diff"
    ),
    pA = pA,
    pdetA = NULL,
    pH = NULL,
    lambda0 = 0.5,
    lambda1 = 1,
    lambda3 = 100,
    kappa1_val = 2, #0.5
    nlags = 4,
    itr = 300000,
    burn = 200000,
    thin = 1,
    save_folder = NULL,
    return = TRUE,
    print_plots = TRUE
  )
tictoc::toc()

df_global_data |>
  select(all_of(c(
      "copper_production_sa_log_diff",
      "world_industrial_production_sa_log_diff",
      "LCPCASH_sa_log_diff"
  ))) |>
  drop_na()
