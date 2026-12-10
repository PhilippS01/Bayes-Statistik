#' Extract the result of a played chess game.
#' @param game A game object returned by play.game().
#' @return Result string: "1-0", "0-1", or "1/2-1/2".
get_result <- function(game) {
  lines <- capture.output(print(game))
  result <- grep('^\\[Result "', lines, value = TRUE)
  
  stopifnot(length(result) == 1)
  
  sub('^\\[Result "([^"]+)"\\]$', '\\1', result)
}

#' Compare manually selected LMR slope values using sequential testing.
#'
#' Each opening is played with both color configurations.
#' A candidate replaces the current best configuration only if
#' its posterior probability of improvement exceeds 0.95.
#'
#' @param book Character vector of FEN opening positions.
#' @param best_slope Initial reference LMR slope.
#' @param candidate_slopes Values to test in the given order.
#' @param tc_base,tc_inc Fixed chess time control.
#' @param rounds_per_batch Number of opening positions per batch
#'   (two games per position, with reversed colors).
#' @param max_batches Maximum number of batches per candidate.
#' @param seed Random seed for sampling opening positions.
#' @param output_dir Directory for PGN and CSV files.
#' @return Data frame summarizing all candidate comparisons.
manual_tuning <- function(
    book,
    best_slope,
    candidate_slopes,
    tc_base,
    tc_inc,
    rounds_per_batch,
    max_batches,
    seed,
    output_dir = "output"
) {
  
  set.seed(seed)
  dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
  
  results <- list()
  game_records <- list()
  
  for (candidate_slope in candidate_slopes) {
    
    reference_slope <- best_slope
    
    cat("\nTesting LMR slope:", reference_slope,
        "vs.", candidate_slope, "\n")
    
    # Create engine configurations
    e.best <- Engine(
      "best",
      params = list(LMR_slope = reference_slope)
    )
    
    e.candidate <- Engine(
      "candidate",
      params = list(LMR_slope = candidate_slope)
    )
    
    # Initialize sequential test
    w <- 0
    d <- 0
    l <- 0
    q <- 0.5
    decision <- "Continue testing"
    match_games <- list()
    
    for (batch in seq_len(max_batches)) {
      
      # Sample new opening positions
      test_book <- sample(book, rounds_per_batch)
      
      for (pos in test_book) {
        
        # Play both color configurations
        game1 <- play.game(
          white = e.best,
          black = e.candidate,
          startpos = pos,
          tc_base = tc_base,
          tc_inc = tc_inc
        )
        
        game2 <- play.game(
          white = e.candidate,
          black = e.best,
          startpos = pos,
          tc_base = tc_base,
          tc_inc = tc_inc
        )
        
        match_games[[length(match_games) + 1]] <- game1
        match_games[[length(match_games) + 1]] <- game2
        
        # Extract and validate results
        r1 <- get_result(game1)
        r2 <- get_result(game2)
        
        stopifnot(
          all(c(r1, r2) %in% c("1-0", "0-1", "1/2-1/2"))
        )
        
        # Count outcomes from the candidate's perspective
        w <- w + (r1 == "0-1") + (r2 == "1-0")
        d <- d + (r1 == "1/2-1/2") + (r2 == "1/2-1/2")
        l <- l + (r1 == "1-0") + (r2 == "0-1")
        
        # Keep individual game data for later tasks
        game_records[[length(game_records) + 1]] <- data.frame(
          Best_slope = reference_slope,
          Candidate_slope = candidate_slope,
          White_slope = c(reference_slope, candidate_slope),
          Black_slope = c(candidate_slope, reference_slope),
          Opening = pos,
          Result = c(r1, r2),
          Time_control = paste(tc_base, tc_inc, sep = "+")
        )
        
        # Posterior probability from Task 5
        q <- pbeta(0.5, w + 1, l + 1, lower.tail = FALSE)
        
        if (q > 0.95) {
          decision <- "Accept candidate"
          break
        } else if (q < 0.05) {
          decision <- "Reject candidate"
          break
        }
      }
      
      if (decision != "Continue testing") break
    }
    
    # Save played games as PGN
    pgn_file <- file.path(
      output_dir,
      paste0("lmr_", reference_slope, "_vs_", candidate_slope, ".pgn")
    )
    
    pgn_lines <- unlist(lapply(match_games, function(game) {
      c(capture.output(print(game)), "")
    }))
    
    writeLines(pgn_lines, pgn_file)
    
    # Collect experiment results
    results[[length(results) + 1]] <- data.frame(
      Best_slope = reference_slope,
      Candidate_slope = candidate_slope,
      Games = w + d + l,
      Wins = w,
      Draws = d,
      Losses = l,
      P_improvement = q,
      Decision = decision
    )
    
    # Update best configuration only after acceptance
    if (decision == "Accept candidate") {
      best_slope <- candidate_slope
    }
    
    # Save data after every completed comparison
    write.csv(
      do.call(rbind, results),
      file.path(output_dir, "results.csv"),
      row.names = FALSE
    )
    
    write.csv(
      do.call(rbind, game_records),
      file.path(output_dir, "games.csv"),
      row.names = FALSE
    )
    
    cat("Games:", w + d + l,
        "| W/D/L:", w, d, l,
        "| P:", round(q, 4),
        "|", decision, "\n")
  }
  
  return(do.call(rbind, results))
}