#' Sub-function of `func_solve_student_scale` used to find the scale of a student
#' law.
#'
#' Alone this function compute the conditional probability of a truncated Student
#' law to be lower/higher than a threshold for a given probabilty, location
#' parameter and degrees of freedom
#'
#' @param sigma Parameter to be minimise. Scale of the Student law
#' @param thresh Numeric specifying the threshold (value) which should only be
#' trespassed a `prob_target`*100% of times
#' @param prob_target Numeric specifying the probability to trespassed the threshold
#' @param mu Numeric specifying the location parameter of the Student law
#' @param df Numeric specifying the degree of freedom of the student law. 3 by default.
#' @param type Character specifying if the student law should be truncated to be
#' negative ("negative") or truncated to be positive ("positive")
#' @return A numeric
func_objective_function <- function(sigma, thresh, prob_target, mu, df, type) {
  # Avoid negative scale
  if (sigma <= 0) return(Inf)
  # P(X < Threshold) -> need to standardise
  p_thresh <- pt((thresh - mu) / sigma, df = df)
  # P(X < 0) or P(X > 0) depending the restriction
  p_zero   <- pt((0 - mu) / sigma, df = df)
  # Set the conditional probability to 0
  prob_cond <- 0

  # Negative troncature
  if (type == "negative") {
    if (p_zero == 0) return(1) # Avoid dividing by 0
    # P(X < Thresh | X < 0)
    # P(X < Thresh) | P(X < 0)
    prob_cond <- p_thresh / p_zero     
  }
  # Positive troncature
  else if (type == "positive") {
    # P(X > Thresh | X > 0)
    # (1 - P(X < Thresh)) | (1 - P(X < 0))
    p_valid_area <- 1 - p_zero
    if (p_valid_area == 0) return(1) # Avoid dividing by 0
    prob_cond <- (1 - p_thresh) / p_valid_area
  }

  # return the absolute deviation between the conditional probability computed
  # And the probability target we want
  # We want to minimise this absolute deviation
  return(abs(prob_cond - prob_target))
}



#' Find the optimal scale for a symmetric Student law truncated positive or negative
#' given a specific location, a specific degree of freedom and a treshold wich
#' should be trespassed only a certain amount of time. 
#'
#' Used to determine the Student law for priors
#'
#' This function use the sub-function `func_objective_function`
#' @param mu Numeric specifying the location parameter of the Student law
#' @param thresh Numeric specifying the threshold (value) which should only be
#' trespassed a `prob_target`*100% of times
#' @param prob_target Numeric specifying the probability to trespassed the threshold
#' @param df Numeric specifying the degree of freedom of the student law. 3 by default.
#' @param type Character specifying if the student law should be truncated to be
#' negative ("negative") or truncated to be positive ("positive")
#' @param low_int Numeric specifying the bottom value of the interval
#' @param high_int Numeric specifying the high value of the interval
#' @return A tibble containing informations of the Student law
func_solve_student_scale <- function(mu, thresh, prob_target, df = 3, type= c("negative", "positive"),
                                     low_int = 0.0001, high_int = 10) { 
  type <- match.arg(type)

  # Optimisation -> Minimise the absolute deviation between the conditional
  # probability and the target probability
  opt <- optimize(
    func_objective_function,
    interval = c(low_int, high_int),
    mu = mu,
    thresh = thresh,
    prob_target = prob_target,
    df = df,
    type = type
  )

  df_res <-
    tibble(
      mu = mu,
      thresh = thresh,
      prob_target = prob_target,
      df = df,
      type = type,
      sigma = opt$minimum
    )
  
  return(df_res)
}



#' Graph of the Student distribution (truncated or not)
#'
#' @param restriction_type Character specifying the type of the restriction to
#' be applied to the Student distribution. Either "negative", "positive" or "none"
#' @param mu Numeric specifying the mode of the Student distribution
#' @param degree_freedom Numeric specifying the degree of freedom of the Student distribution
#' @param sigma Numeric specifying the standard deviation of the Student distribution
#' @param threshold Numeric specifying a potential threshold 
#' @param print_output Logical specifying whether the graph should be printed or not. TRUE by default
#' @param return_output Logical specifying whether the graph should be returned or not. FALSE by default
#' @return A graph
func_graph_st_distrib <- function(restriction_type = c("negative", "positive", "none"),
                                 mu, degree_freedom, sigma, lambda = 0, threshold, print_output = TRUE,
                                 return_output = FALSE){
  restriction_type <- match.arg(restriction_type)

  # Define the range of the x axis for the graph
  if (restriction_type == "negative") {
    x_seq <- seq(-3, 1, length.out = 2000)
  } else if (restriction_type == "positive") {
    x_seq <- seq(-1, 3, length.out = 2000)
  } else {
    x_seq <- seq((-2-mu), (2+mu), length.out = 2000)
  }
  
  # Compute the normalisation factor -> inflate the curve so that it is egal to 1
  # After the truncature
  if (restriction_type == "negative") {
    # Aire sous la courbe de -infini à 0
    norm_factor <- pt((0 - mu) / sigma, df = degree_freedom, ncp = lambda)
  } else if (restriction_type == "positive") {
    # Aire sous la courbe de 0 à +infini
    norm_factor <- 1 - pt((0 - mu) / sigma, df = degree_freedom, ncp = lambda)
  } else {
    norm_factor <- 1
  }

  norm_factor

  # Compute the density point by point
  # Formula of the Student Location-Scale : (1/sigma) * dt((x-mu)/sigma, df)
  y_raw <- (1 / sigma) * dt((x_seq - mu) / sigma, df = degree_freedom, ncp = lambda)


  # Applied the truncature
  y_truncated <- y_raw
  if (restriction_type == "negative") {
    y_truncated[x_seq >= 0] <- 0      # On met à 0 tout ce qui est positif
  } else if (restriction_type == "positive"){
    y_truncated[x_seq <= 0] <- 0      # On met à 0 tout ce qui est négatif
  }

  # E. Normalisation so that the area under the curve is equal to 1
  y_final <- y_truncated / norm_factor


  df <- tibble(x = x_seq, y = y_final)

  subtitle_text <-
    glue("Student truncated | Mu = {mu} | Sigma = {round(sigma, 4)} | df = {degree_freedom} | NCP = {round(lambda,4)}") 

  if (restriction_type == "negative") {
    xlim_set <- c(min(threshold*1.5, -1.5), 0.5)
  } else if (restriction_type == "positive"){
    xlim_set <- c(-0.5, max(threshold*1.5, 1.5))
  } else {
    xlim_set <- c(min(threshold*1.5-mu, -1.5-mu), max(threshold*1.5+mu, 1.5+mu))
  }

  # Create graph
  graph <-
    df |>
    ggplot(aes(x = x, y = y)) +
    # Area under the curve
    geom_area(fill = ifelse(restriction_type == "negative", "#E74C3C", "#27AE60"),              
              alpha = 0.3) +
    # Contour line
    geom_line(color = ifelse(restriction_type == "negative", "#C0392B", "#27AE60"),              
              linewidth = 1) +
    # Line at 0
    geom_vline(xintercept = 0, linewidth = 1, color = "black") +
    geom_vline(xintercept = threshold, linetype = "dotted", color = "blue") +
    labs(title = "Density",
         subtitle = subtitle_text,
         x = "x",
         y = "Density f(x)")  
    # Make good coord
    coord_cartesian(xlim = xlim_set)
    
    if (lambda == 0) {
      graph <- 
        graph +
        geom_vline(xintercept = mu, linetype = "dashed", color = "black")
    }

  if (print_output == TRUE) {
    print(graph)
  }

  if (return_output == TRUE) {
    return(graph)
  }
}


#' Draw values for a given Student distribution
#'
#' @param n Numeric specifying the number of good draws to return
#' @param mu Numeric specifying the location parameter of the Student distribution
#' @param sigma Numeric specifying the standard deviation of the Student distribution 
#' @param df Numeric specifying the degree of freedom of the Student distribution
#' @param lambda Numeric specifying the Non-Central parameter of the Student distribution
#' @param sign_res Character specifying the sign restriction to be applied to
#' the Student distribution. Either "negative", "positive" or "none"
#' @return 
func_draw_trunc_student <- function(n, mu, sigma, df, lambda = 0,
                                    sign_res = c("negative", "positive", "none"),
                                    seed = NULL) {
  if (!is.null(seed)) {
    set.seed(seed)
  }
  
  sign_res <- match.arg(sign_res)

  # Initiate the vector of draws
  draws <- numeric(0)
  
  # Loop until we have n valid draws
  while(length(draws) < n) {
    # # Draws values of the student law
    batch <- mu + sigma * rt(n, df = df, ncp = lambda)
    
    # Filter given the sign restriction
    if (sign_res == "negative") {
      valid <- batch[batch < 0]
    } else if (sign_res == "positive") {
      valid <- batch[batch > 0]
    } else {
      valid <- batch 
    }

    # Add new valid draws to the result vector
    draws <- c(draws, valid)
  }
  
  # Return the first n valid draws
  return(draws[1:n])
}


#' Optimize to get the lambda and sigma parameters given a location parameter and a degree of freedom
#'
#' @details used to find lambda and sigma to be used for the prior of det(A).
#' Minimize the difference between the theoretical probability and the target we want
#' for P(X<=0) and P(X > 1) cojointly
#'
#' @param p1 Numeric indicating the location parameter of the Student distribution.
#' It will remain fixed.
#' @param sigma1 Numeric specifying the standard deviation parameter for the starting value.
#' Should be the one find through a numeric draws
#' @param degree_freedom Numeric specifying the degree of freedom of the Student distribution.
#' It will remain fixed. 3 by default
#' @param target_p_inf_0 Numeric specifying the probability target for P(X<=0).
#' Should be the one given from numeric draws of det(A)
#' @param target_p_sup_1 Numeric specifying the probability target for P(X>1).
#' Should be the one given from numeric draws of det(A)
#' @param print_output Logical specifying if we want to print output. FALSE by default
#' @param return_output Logical specifying if we want to return the parameters
#' of the final Student distribution. True by default.
#' @return 
func_solve_det_A_lambda_sigma <- function(p1, sigma1, degree_freedom = 3, target_p_inf_0, target_p_sup_1,
                                          print_output = FALSE, return_output = TRUE) {
  
  # Define the loss function
  # Take value of df, lambda and sigma and compute the difference 
  loss_function <- function(params) {
    lam_test <- params[1]
    sigma_test <- params[2]
    
    # Compute theoretical probabilities given the parameters
    # Standardize the value
    # Search P(X <= 0)
    p_inf_0_theo <- pt((0 - p1) / sigma_test, df = degree_freedom, ncp = lam_test)
    # Search P(X > 1)
    p_sup_1_theo <- pt((1 - p1) / sigma_test, df = degree_freedom, ncp = lam_test, lower.tail = FALSE)
    
    # Compute the Mean Square error between theoretical probability and the target we want
    error <- (p_inf_0_theo - target_p_inf_0)^2 + (p_sup_1_theo - target_p_sup_1)^2

    # Error to minimize
    return(error)
  }
  
  # Starting values for the otpimization
  # Optimize lambda and sigma parameters ; mu and df are fixed
  # Start with a standard degree of freedom of 3, non non-centrality
  # Take the standard error found empirically
  starting_values <- c(lambda = 0, sigma = sigma1)
  
  # Minimize the error
  # Use "L-BFGS-B" to born the values
  opt <- optim(par = starting_values, 
               fn = loss_function, 
               method = "L-BFGS-B",
               lower = c(-20, 0.01), 
               upper = c(20, 20)) 
  
  # Extract final df, lambda and sigma
  lam_final <- opt$par[1]
  sigma_final <- opt$par[2]

  # Compute the probabilities given final parameters
  # P(X <= 0)
  p_inf_0_final <- pt((0 - p1) / sigma_final, df = degree_freedom, ncp = lam_final)
  # P(X > 1)
  p_sup_1_final <- pt((1 - p1) / sigma_final, df = degree_freedom, ncp = lam_final, lower.tail = FALSE)
  
  # Print results if wanted
  if (print_output == TRUE) {
    cat("==================================================\n")
    cat(" OPTIMIZATION RESULTS\n")
    cat("==================================================\n")
    cat("Fixed parameters : p1 =", p1, "| df =", degree_freedom, "\n")
    cat("Given Standard deviation =", sigma1, "\n")
    cat("--------------------------------------------------\n")
    cat(" FINAL PARAMETERS :\n")
    cat(" -> Degree of freedom :", round(degree_freedom, 4), "\n")
    cat(" -> Non-Centrality  :", round(lam_final, 4), "\n")
    cat(" -> Standard deviation  :", round(sigma_final, 4), "\n")
    cat("--------------------------------------------------\n")
    cat(" CHECK TARGET :\n")
    cat("P(X < 0) | Target :", round(target_p_inf_0 * 100, 3), "% | Obtenue :", round(p_inf_0_final * 100, 3), "%\n")
    cat("P(X > 1) | Cible :", round(target_p_sup_1 * 100, 3), "% | Obtenue :", round(p_sup_1_final * 100, 3), "%\n")
    cat("==================================================\n")
  }
  
  # Return final parameters if wanted
  if (return_output == TRUE) {
    return(list(mu = p1, degree_freedom = degree_freedom, lambda1 = lam_final, sigma = sigma_final))
  }
}
