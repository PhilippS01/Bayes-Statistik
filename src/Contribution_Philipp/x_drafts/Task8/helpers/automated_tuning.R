#' Extract the result of a played chess game.
#' @param game A game object returned by play.game().
#' @return Result string: "1-0", "0-1", or "1/2-1/2".
get_result <- function(game) {
  lines <- capture.output(print(game))
  result <- grep('^\\[Result "', lines, value = TRUE)
  
  stopifnot(length(result) == 1)
  
  sub('^\\[Result "([^"]+)"\\]$', '\\1', result)
}

#' Play a match between two LMR slope configurations.
#'
#' Each randomly sampled opening position is played twice
#' with reversed colors. The number of games is fixed.
#'
#' @param book Character vector of FEN opening positions.
#' @param slope1 LMR slope of the first engine.
#' @param slope2 LMR slope of the second engine.
#' @param tc_base,tc_inc Fixed chess time control.
#' @param n_rounds Number of opening positions to play.
#'
#' @return Data frame containing individual game results
#'   and the corresponding engine configurations.
play_match <- function(
    book,
    slope1,
    slope2,
    tc_base,
    tc_inc,
    n_rounds
) {
  
  e1 <- Engine(
    paste0("LMR_", slope1),
    params = list(LMR_slope = slope1)
  )
  
  e2 <- Engine(
    paste0("LMR_", slope2),
    params = list(LMR_slope = slope2)
  )
  
  test_book <- sample(book, n_rounds)
  game_records <- list()
  
  for (pos in test_book) {
    
    game1 <- play.game(
      white = e1,
      black = e2,
      startpos = pos,
      tc_base = tc_base,
      tc_inc = tc_inc
    )
    
    game2 <- play.game(
      white = e2,
      black = e1,
      startpos = pos,
      tc_base = tc_base,
      tc_inc = tc_inc
    )
    
    r1 <- get_result(game1)
    r2 <- get_result(game2)
    
    stopifnot(
      all(c(r1, r2) %in% c("1-0", "0-1", "1/2-1/2"))
    )
    
    game_records[[length(game_records) + 1]] <- data.frame(
      White_slope = c(slope1, slope2),
      Black_slope = c(slope2, slope1),
      Opening = pos,
      Result = c(r1, r2),
      Time_control = paste(tc_base, tc_inc, sep = "+")
    )
  }
  
  return(do.call(rbind, game_records))
}

#' Fit the Bayesian Elo rating model to the observed games.
#'
#' @param games Data frame containing individual game results.
#' @param model Compiled Stan rating model.
#' @param seed Random seed for posterior sampling.
#' @param fit_file Optional file path for saving the Stan fit object.
#'
#' @return Matrix of posterior rating draws, with one
#'   column per LMR slope configuration.
fit_rating_model <- function(
    games,
    model,
    seed = 42,
    fit_file = NULL
) {
  
  games$White_slope <- round(games$White_slope, 8)
  games$Black_slope <- round(games$Black_slope, 8)
  
  slopes <- sort(unique(c(
    games$White_slope,
    games$Black_slope
  )))
  
  stan_data <- list(
    N = nrow(games),
    K = length(slopes),
    white = match(games$White_slope, slopes),
    black = match(games$Black_slope, slopes),
    outcome = match(
      games$Result,
      c("1-0", "1/2-1/2", "0-1")
    )
  )
  
  fit <- model$sample(
    data = stan_data,
    seed = seed,
    iter_sampling = 4000,
    refresh = 0
  )
  
  # Save the fitted Stan model
  if (!is.null(fit_file)) {
    fit$save_object(file = fit_file)
  }
  
  rating_draws <- as_draws_matrix(
    fit$draws("rating")
  )
  
  rating_draws <- rating_draws[
    , paste0("rating[", seq_along(slopes), "]"),
    drop = FALSE
  ]
  
  colnames(rating_draws) <- as.character(slopes)
  
  return(rating_draws)
}

#' Normalize LMR slope values to the interval [0, 1].
#'
#' @param x LMR slope values.
#' @param lower_bound,upper_bound Search space boundaries.
#'
#' @return Normalized parameter values.
normalize_slope <- function(x, lower_bound, upper_bound) {
  
  (x - lower_bound) / (upper_bound - lower_bound)
}

#' Compute the squared exponential kernel matrix.
#'
#' @param x1,x2 Vectors of normalized parameter values.
#' @param lengthscale Kernel lengthscale.
#' @param signal_sd Signal standard deviation.
#'
#' @return Kernel covariance matrix.
rbf_kernel <- function(x1, x2, lengthscale, signal_sd) {
  
  distances <- outer(x1, x2, "-")
  
  signal_sd^2 * exp(
    -distances^2 / (2 * lengthscale^2)
  )
}

#' Compute the Gaussian process posterior.
#'
#' Posterior mean Elo ratings are treated as noisy observations.
#' Their posterior covariance matrix is used as observation noise.
#'
#' @param rating_draws Matrix of posterior Elo rating draws.
#' @param x_grid Parameter values at which to evaluate the GP.
#' @param lower_bound,upper_bound Search space boundaries.
#' @param gp_mean Constant GP prior mean.
#' @param lengthscale Kernel lengthscale.
#' @param signal_sd Signal standard deviation.
#'
#' @return Data frame containing GP posterior means
#'   and standard deviations.
gp_posterior <- function(
    rating_draws,
    x_grid,
    lower_bound,
    upper_bound,
    gp_mean,
    lengthscale,
    signal_sd
) {
  
  # Observed parameter values
  slopes <- as.numeric(colnames(rating_draws))
  
  # Observations and observation noise
  y <- colMeans(rating_draws)
  Sigma_elo <- cov(rating_draws)
  
  # Normalize parameter values
  x <- normalize_slope(
    slopes, lower_bound, upper_bound
  )
  
  x_star <- normalize_slope(
    x_grid, lower_bound, upper_bound
  )
  
  # Kernel matrices
  K <- rbf_kernel(x, x, lengthscale, signal_sd)
  
  K_star <- rbf_kernel(
    x, x_star, lengthscale, signal_sd
  )
  
  # Covariance including observation noise
  A <- K + Sigma_elo + diag(1e-8, length(x))
  
  # Posterior mean
  mu <- gp_mean + drop(
    t(K_star) %*% solve(A, y - gp_mean)
  )
  
  # Posterior variance
  variance <- signal_sd^2 -
    colSums(K_star * solve(A, K_star))
  
  # Posterior standard deviation
  sigma <- sqrt(pmax(variance, 0))
  
  return(data.frame(
    Slope = x_grid,
    Mean = mu,
    SD = sigma
  ))
}

#' Select the next parameter value using UCB.
#'
#' Previously evaluated parameter values are excluded.
#'
#' @param prediction Data frame containing GP predictions and UCB.
#' @param tested_slopes Previously evaluated parameter values.
#'
#' @return Next LMR slope to evaluate.
select_candidate <- function(prediction, tested_slopes) {
  
  available <- vapply(
    prediction$Slope,
    function(x) all(abs(x - tested_slopes) > 1e-8),
    logical(1)
  )
  
  candidates <- prediction[available, ]
  
  stopifnot(nrow(candidates) > 0)
  
  return(candidates$Slope[which.max(candidates$UCB)])
}

#' Perform automated LMR slope tuning using Bayesian optimization.
#'
#' An initial round-robin tournament is followed by iterative
#' parameter selection using Gaussian process regression and UCB.
#'
#' @param book Character vector of FEN opening positions.
#' @param initial_slopes Initial LMR slope configurations.
#' @param tc_base,tc_inc Fixed chess time control.
#' @param n_rounds Number of opening positions per comparison.
#' @param n_iterations Number of optimization iterations.
#' @param model Compiled Stan rating model.
#' @param lower_bound,upper_bound Search space boundaries.
#' @param gp_mean Constant GP prior mean.
#' @param lengthscale Kernel lengthscale.
#' @param signal_sd Signal standard deviation.
#' @param kappa UCB exploration weight.
#' @param seed Random seed.
#' @param output_dir Directory for experiment results.
#'
#' @return List containing game results, optimization history
#'   and final rating estimates.
automated_tuning <- function(
    book,
    initial_slopes,
    tc_base,
    tc_inc,
    n_rounds,
    n_iterations,
    model,
    lower_bound,
    upper_bound,
    gp_mean,
    lengthscale,
    signal_sd,
    kappa,
    seed = 42,
    output_dir = "output"
) {
  
  set.seed(seed)
  
  dir.create(
    output_dir,
    showWarnings = FALSE,
    recursive = TRUE
  )
  
  games <- data.frame()
  history <- list()
  
  # Candidate grid
  x_grid <- round(
    seq(lower_bound, upper_bound, length.out = 301),
    8
  )
  
  # Initial tournament
  pairs <- combn(initial_slopes, 2)
  
  for (i in seq_len(ncol(pairs))) {
    
    cat(
      "\nInitial match:",
      pairs[1, i], "vs.", pairs[2, i], "\n"
    )
    
    new_games <- play_match(
      book = book,
      slope1 = pairs[1, i],
      slope2 = pairs[2, i],
      tc_base = tc_base,
      tc_inc = tc_inc,
      n_rounds = n_rounds
    )
    
    games <- rbind(games, new_games)
    
    write.csv(
      games,
      file.path(output_dir, "games.csv"),
      row.names = FALSE
    )
  }
  
  # Optimization loop
  for (iteration in 0:n_iterations) {
    
    cat("\nOptimization stage:", iteration, "\n")
    
    # Fit rating model
    rating_draws <- fit_rating_model(
      games,
      model,
      seed = seed + iteration,
      fit_file = if (iteration == n_iterations) {
        file.path(output_dir, "fit.rds")
      } else {
        NULL
      }
    )
    
    tested_slopes <- as.numeric(
      colnames(rating_draws)
    )
    
    ratings <- data.frame(
      Slope = tested_slopes,
      Mean = colMeans(rating_draws),
      SD = apply(rating_draws, 2, sd)
    )
    
    # Compute GP posterior
    prediction <- gp_posterior(
      rating_draws = rating_draws,
      x_grid = x_grid,
      lower_bound = lower_bound,
      upper_bound = upper_bound,
      gp_mean = gp_mean,
      lengthscale = lengthscale,
      signal_sd = signal_sd
    )
    
    # Acquisition function
    prediction$UCB <- prediction$Mean +
      kappa * prediction$SD
    
    # Select next configuration
    next_slope <- NA_real_
    
    if (iteration < n_iterations) {
      
      next_slope <- select_candidate(
        prediction,
        tested_slopes
      )
    }
    
    # Store current optimization stage
    history[[iteration + 1]] <- list(
      iteration = iteration,
      ratings = ratings,
      rating_draws = rating_draws,
      prediction = prediction,
      next_slope = next_slope
    )
    
    saveRDS(
      history,
      file.path(output_dir, "history.rds")
    )
    
    # Stop after final evaluation
    if (iteration == n_iterations) {
      break
    }
    
    cat("Selected LMR slope:", next_slope, "\n")
    
    # Compare new engine against all previous configurations
    for (slope in tested_slopes) {
      
      cat("Playing:", slope, "vs.", next_slope, "\n")
      
      new_games <- play_match(
        book = book,
        slope1 = slope,
        slope2 = next_slope,
        tc_base = tc_base,
        tc_inc = tc_inc,
        n_rounds = n_rounds
      )
      
      games <- rbind(games, new_games)
      
      write.csv(
        games,
        file.path(output_dir, "games.csv"),
        row.names = FALSE
      )
    }
  }
  
  # Final rating estimates
  final_ratings <- ratings[
    order(ratings$Mean, decreasing = TRUE),
  ]
  
  write.csv(
    final_ratings,
    file.path(output_dir, "final_ratings.csv"),
    row.names = FALSE
  )
  
  return(list(
    games = games,
    history = history,
    final_ratings = final_ratings
  ))
}