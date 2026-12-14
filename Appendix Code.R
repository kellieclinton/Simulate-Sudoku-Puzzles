#Appendix


library(dplyr)
library(ggplot2)
library(tidyr)
library(gt)

set.seed(42)

 
# Blank Matrix
is_valid <- function(grid, row, col, num) {
  if (num %in% grid[row, ] || num %in% grid[, col]) {
    return(FALSE)
  }
  
  # 3x3 subgrid
  start_row <- ((row - 1) %/% 3) * 3 + 1
  start_col <- ((col - 1) %/% 3) * 3 + 1
  subgrid <- grid[start_row:(start_row + 2), start_col:(start_col + 2)]
  
  if (num %in% subgrid) {
    return(FALSE)
  }
  return(TRUE)
}

difficulty_levels <- list(
  "05" = 5,
  "10" = 10,
  "15" = 15,
  "20" = 20,
  "25" = 25,
  "30" = 30
)

# Generate a completed Sudoku board
generate_full_board <- function() {
  board <- matrix(0, nrow = 9, ncol = 9)
  for (r in 1:9) {
    for (c in 1:9) {
      board[r, c] <- ((r - 1) * 3 +
                        floor((r - 1) / 3) +
                        (c - 1)) %% 9 + 1
    }
  }
  
  row_order <- unlist(
    lapply(sample(0:2), function(b) {
      b * 3 + sample(1:3)
    })
  )
  
  col_order <- unlist(
    lapply(sample(0:2), function(b) {
      b * 3 + sample(1:3)
    })
  )
  
  digits <- sample(1:9)
  board <- board[row_order, col_order]
  board <- matrix(digits[board], nrow = 9)
  return(board)
}


# Generate puzzle by removing numbers
simulate_sudoku <- function(holes = 45) {
  full_board <- generate_full_board()
  puzzle <- full_board
  remove_indices <- sample(1:81, size = holes)
  puzzle[remove_indices] <- 0
  return(list(
    puzzle = puzzle,
    solution = full_board
  ))
}

# --- Run Simulation ---
sim <- simulate_sudoku(holes = 10)
print("Generated Puzzle:")
print(sim$puzzle)

#Solve the puzzle

 
# Initialize tracking counters
new_tracker <- function() {
  tracker <- new.env()
  tracker$candidate_attempts <- 0 # numbers the algorithm actually tries to place
  tracker$validity_checks <- 0 #is_valid() to determine whether a number is allowed
  tracker$backtracks <- 0
  tracker$recursive_calls <- 0
  tracker$placements <- 0
  return(tracker)
}

# Standard backtracking solver with tracking
solve_sudoku_tracked <- function(grid, tracker = NULL) {
  if (is.null(tracker)) {
    tracker <- new_tracker()
  }
  
  tracker$recursive_calls <- tracker$recursive_calls + 1
  empty_cells <- which(grid == 0, arr.ind = TRUE)
  
  # Check whether puzzle is solved
  if (nrow(empty_cells) == 0) {
    return(list(
      solution = grid,
      candidate_attempts = tracker$candidate_attempts,
      validity_checks = tracker$validity_checks,
      backtracks = tracker$backtracks,
      recursive_calls = tracker$recursive_calls,
      placements = tracker$placements
    ))
  }
  
  # Select the first empty cell
  row <- empty_cells[1, 1]
  col <- empty_cells[1, 2]
  
  for (num in 1:9) {
    tracker$validity_checks <- tracker$validity_checks + 1
    if (is_valid(grid, row, col, num)) {
      tracker$candidate_attempts <- tracker$candidate_attempts + 1
      grid[row, col] <- num
      tracker$placements <- tracker$placements + 1
      result <- solve_sudoku_tracked(grid, tracker)
      
      if (!is.null(result)) {
        return(result)
      }
      
      tracker$backtracks <- tracker$backtracks + 1
      grid[row, col] <- 0
    }
  }
  
  return(NULL)
}

# Solve using backtracking
solved_backtrack <- solve_sudoku_tracked(sim$puzzle)
print(solved_backtrack$solution)

# Print performance metrics
solved_backtrack[c(
  "candidate_attempts",
  "backtracks",
  "recursive_calls",
  "placements"
)]

 
# Find valid candidates and count validity checks
get_candidates <- function(grid, row, col, tracker) {
  valid_nums <- c()
  for (num in 1:9) {
    tracker$validity_checks <- tracker$validity_checks + 1
    if (is_valid(grid, row, col, num)) {
      valid_nums <- c(valid_nums, num)
    }
  }
  return(valid_nums)
}


# MRV solver with tracking
solve_sudoku_smart <- function(grid, tracker = NULL) {
  if (is.null(tracker)) {
    tracker <- new_tracker()
  }
  
  tracker$recursive_calls <- tracker$recursive_calls + 1
  empty_cells <- which(grid == 0, arr.ind = TRUE)
  
  if (nrow(empty_cells) == 0) {
    return(list(
      solution = grid,
      candidate_attempts = tracker$candidate_attempts,
      validity_checks = tracker$validity_checks,
      backtracks = tracker$backtracks,
      recursive_calls = tracker$recursive_calls,
      placements = tracker$placements
    ))
  }
  
  best_row <- NULL
  best_col <- NULL
  best_candidates <- NULL
  
  # Find the cell with the fewest candidates
  for (i in 1:nrow(empty_cells)) {
    r <- empty_cells[i, 1]
    c <- empty_cells[i, 2]
    
    cands <- get_candidates(grid, r, c, tracker)
    # Dead end: no valid candidates
    if (length(cands) == 0) {
      return(NULL)
    }
    
    if (is.null(best_candidates) ||
        length(cands) < length(best_candidates)) {
      
      best_row <- r
      best_col <- c
      best_candidates <- cands
      if (length(cands) == 1) break
    }
  }
  
  # Try candidates for the selected cell
  for (num in best_candidates) {
    tracker$candidate_attempts <- tracker$candidate_attempts + 1
    grid[best_row, best_col] <- num
    tracker$placements <- tracker$placements + 1
    result <- solve_sudoku_smart(grid, tracker)
    
    if (!is.null(result)) {
      return(result)
    }
    
    # Undo placement after a failed attempt
    tracker$backtracks <- tracker$backtracks + 1
    grid[best_row, best_col] <- 0
  }
  return(NULL)
}

smart_run <- solve_sudoku_smart(sim$puzzle)
is.null(smart_run)

# Compare on the exact same puzzle
print(smart_run$solution)
cat("Total blanks:", sum(sim$puzzle == 0), "\n")
cat("Candidate attempts:", smart_run$candidate_attempts, "\n")
cat("Validity checks:", smart_run$validity_checks, "\n")
cat("Backtracks:", smart_run$backtracks, "\n")
cat("Recursive calls:", smart_run$recursive_calls, "\n")
cat("Placements:", smart_run$placements, "\n")

# Correctness Check

 
# Check whether the solution is a valid completed Sudoku grid
check_solution <- function(grid) {
  
  # Check dimensions and that all cells are filled
  if (!all(dim(grid) == c(9, 9)) || any(grid == 0)) {
    return(FALSE)
  }
  
  # Check rows
  if (!all(apply(grid, 1, function(x) {
    identical(sort(as.integer(x)), 1:9)
  }))) {
    return(FALSE)
  }
  
  # Check columns
  if (!all(apply(grid, 2, function(x) {
    identical(sort(as.integer(x)), 1:9)
  }))) {
    return(FALSE)
  }
  
  # Check 3x3 boxes
  for (r in seq(1, 9, by = 3)) {
    for (c in seq(1, 9, by = 3)) {
      block <- grid[r:(r+2), c:(c+2)]
      
      if (!identical(sort(as.integer(block)), 1:9)) {
        return(FALSE)
      }
    }
  }
  
  return(TRUE)
}

check_solution(smart_run$solution)

 
# Create Board
create_initial_board <- function(puzzle) {
  board <- puzzle
  
  for (box_row in seq(1, 9, by = 3)) {
    for (box_col in seq(1, 9, by = 3)) {
      
      rows <- box_row:(box_row + 2)
      cols <- box_col:(box_col + 2)
      
      box <- board[rows, cols]
      
      missing_numbers <- setdiff(
        1:9,
        box[box != 0]
      )
      
      empty_positions <- which(box == 0)
      
      # Explicitly specify sample size to avoid R's sample(5) issue
      box[empty_positions] <- sample(
        missing_numbers,
        size = length(missing_numbers)
      )
      
      board[rows, cols] <- box
    }
  }
  
  return(board)
}


#Create Object Fnct

 
sudoku_energy <- function(board) {
  
  row_errors <- 0
  col_errors <- 0
  
  for (i in 1:9) {
    
    # Count duplicate numbers in each row
    row_counts <- tabulate(board[i, ], nbins = 9)
    row_errors <- row_errors +
      (9 - sum(row_counts > 0))
    
    # Count duplicate numbers in each column
    col_counts <- tabulate(board[, i], nbins = 9)
    col_errors <- col_errors +
      (9 - sum(col_counts > 0))
  }
  
  row_errors + col_errors
}


# Create a Neighbor Fnct - This randomly swaps two originally empty cells within the same 3 × 3 box.

 
# Identify eligible boxes once per puzzle
get_eligible_boxes <- function(puzzle) {
  
  eligible_boxes <- list()
  
  for (box_row in seq(1, 9, by = 3)) {
    for (box_col in seq(1, 9, by = 3)) {
      
      rows <- box_row:(box_row + 2)
      cols <- box_col:(box_col + 2)
      
      empty_positions <- which(
        puzzle[rows, cols] == 0
      )
      
      if (length(empty_positions) >= 2) {
        eligible_boxes[[length(eligible_boxes) + 1]] <-
          list(
            rows = rows,
            cols = cols,
            positions = empty_positions
          )
      }
    }
  }
  
  eligible_boxes
}

# Generate a neighbor and calculate its energy efficiently

make_neighbor <- function(board, eligible_boxes) {
  
  if (length(eligible_boxes) == 0) return(board)
  
  chosen <- eligible_boxes[[
    sample.int(length(eligible_boxes), 1)
  ]]
  
  rows <- chosen$rows
  cols <- chosen$cols
  
  box <- board[rows, cols]
  
  positions <- sample(chosen$positions, 2)
  
  temp <- box[positions[1]]
  box[positions[1]] <- box[positions[2]]
  box[positions[2]] <- temp
  
  board[rows, cols] <- box
  
  board
}

# Build the simulated annealing algorithm

 
solve_sudoku_annealing <- function(
    puzzle,
    initial_temp = 5,
    cooling_rate = 0.99,
    max_iterations = 100000) {
  
  board <- create_initial_board(puzzle)
  
  # Calculate eligible boxes once
  eligible_boxes <- get_eligible_boxes(puzzle)
  
  current_energy <- sudoku_energy(board)
  
  best_board <- board
  best_energy <- current_energy
  
  temperature <- initial_temp
  
  iterations <- 0
  accepted_moves <- 0
  
  while (iterations < max_iterations &&
         best_energy > 0 &&
         temperature > 0.001) {
    
    iterations <- iterations + 1
    
    # Generate a neighbor
    neighbor <- make_neighbor(board, eligible_boxes)
    new_energy <- sudoku_energy(neighbor)
    
    # Accept or reject the proposed move
    if (new_energy < current_energy ||
        runif(1) < exp((current_energy - new_energy) / temperature)) {
      board <- neighbor
      current_energy <- new_energy
      accepted_moves <- accepted_moves + 1
    }
    
    # Update the best solution
    if (current_energy < best_energy) {
      best_board <- board
      best_energy <- current_energy
    }
    
    # Cool the temperature
    temperature <- temperature * cooling_rate
  }
  
  return(list(
    solution = if (best_energy == 0) best_board else NULL,
    best_board = best_board,
    best_energy = best_energy,
    iterations = iterations,
    accepted_moves = accepted_moves,
    solved = best_energy == 0
  ))
}


 
# Run and Record Each Algorithm
run_solver <- function(solver, puzzle, difficulty, puzzle_id, algorithm) {
  
  # Time the actual solver
  solver_start <- proc.time()[["elapsed"]]
  result <- solver(puzzle)
  solver_elapsed <- proc.time()[["elapsed"]] - solver_start
  
  # Time solution verification
  verify_start <- proc.time()[["elapsed"]]
  
  solved <- !is.null(result) &&
    !is.null(result$solution) &&
    check_solution(result$solution) &&
    all(result$solution[puzzle != 0] == puzzle[puzzle != 0])
  
  verify_elapsed <- proc.time()[["elapsed"]] - verify_start
  
  get_metric <- function(name) {
    if (is.null(result) || is.null(result[[name]])) {
      return(NA_real_)
    }
    result[[name]]
  }
  
  data.frame(
    difficulty = difficulty,
    puzzle = puzzle_id,
    algorithm = algorithm,
    candidate_attempts = get_metric("candidate_attempts"),
    validity_checks = get_metric("validity_checks"),
    backtracks = get_metric("backtracks"),
    recursive_calls = get_metric("recursive_calls"),
    iterations = get_metric("iterations"),
    accepted_moves = get_metric("accepted_moves"),
    best_energy = get_metric("best_energy"),
    solved = solved,
    time_seconds = solver_elapsed,
    verification_seconds = verify_elapsed
  )
}

# Simulate all Puzzles


n_simulations <- 1000

solvers <- list(
  Standard = solve_sudoku_tracked,
  MRV = solve_sudoku_smart,
  Annealing = solve_sudoku_annealing
)

results_list <- vector(
  "list",
  n_simulations * length(difficulty_levels) * length(solvers)
)

puzzle_bank <- list()
k <- 1

generation_time <- 0
solver_time <- 0
total_time <- system.time({
  loop_start <- Sys.time()
  
  for (difficulty in names(difficulty_levels)) {
    holes <- difficulty_levels[[difficulty]]
    
    for (i in 1:n_simulations) {
      
      # Time puzzle generation
      gen_start <- proc.time()[["elapsed"]]
      sim <- simulate_sudoku(holes)
      generation_time <- generation_time +
        (proc.time()[["elapsed"]] - gen_start)
      
      puzzle_bank[[paste(difficulty, i, sep = "_")]] <- sim$puzzle
      
      # Run all three algorithms on the same puzzle
      for (algorithm in names(solvers)) {
        one_result <- run_solver(
          solver = solvers[[algorithm]],
          puzzle = sim$puzzle,
          difficulty = difficulty,
          puzzle_id = i,
          algorithm = algorithm
        )
        
        results_list[[k]] <- one_result
        solver_time <- solver_time + one_result$time_seconds
        k <- k + 1
      }
    }
    cat("Finished:", difficulty, "\n")
  }
  
  simulation_results <- do.call(rbind, results_list)
  loop_end <- Sys.time()
  
})[["elapsed"]]


loop_runtime <- as.numeric(
  difftime(loop_end, loop_start, units = "secs")
)

# Timing summaries
cat("Actual loop runtime:", loop_runtime, "seconds\n")
cat("Generation time:", generation_time, "seconds\n")
cat("Solver time:", solver_time, "seconds\n")
cat("Total experiment runtime:", total_time, "seconds\n")

cat(
  "Sum of individual solver times:",
  sum(simulation_results$time_seconds, na.rm = TRUE),
  "seconds\n"
)

# Total time by algorithm
aggregate(
  time_seconds ~ algorithm,
  data = simulation_results,
  FUN = sum
)

# Success rates
aggregate(
  solved ~ difficulty + algorithm,
  data = simulation_results,
  FUN = mean
)

# Average runtime
aggregate(
  time_seconds ~ difficulty + algorithm,
  data = simulation_results,
  FUN = mean
)

# Standard and MRV performance
aggregate(
  cbind(
    candidate_attempts,
    validity_checks,
    backtracks,
    recursive_calls
  ) ~ difficulty + algorithm,
  data = subset(
    simulation_results,
    algorithm != "Annealing"
  ),
  FUN = mean,
  na.rm = TRUE
)

# Simulated Annealing performance
aggregate(
  cbind(
    iterations,
    accepted_moves,
    best_energy
  ) ~ difficulty,
  data = subset(
    simulation_results,
    algorithm == "Annealing"
  ),
  FUN = mean,
  na.rm = TRUE
)

# Standard deviation of runtime
aggregate(
  time_seconds ~ difficulty + algorithm,
  data = simulation_results,
  FUN = sd
)

aggregate(
  cbind(time_seconds, verification_seconds) ~ algorithm,
  data = simulation_results,
  FUN = sum
)


# Check


# Check column names and data types
names(simulation_results)
str(simulation_results)

# Check average solver runtime
aggregate(
  time_seconds ~ difficulty + algorithm,
  data = simulation_results,
  FUN = mean
)

# Check total recorded solver time
sum(simulation_results$time_seconds, na.rm = TRUE)


# Results


# Summary Table
# Make difficulty an ordered factor
simulation_results$difficulty <- factor(
  simulation_results$difficulty,
  levels = c("05", "10", "15", "20", "25", "30")
)

# Overall performance summary
performance_summary <- simulation_results %>%
  group_by(difficulty, algorithm) %>%
  summarise(
    success_rate = mean(solved) * 100,
    avg_runtime = mean(time_seconds),
    sd_runtime = sd(time_seconds),
    .groups = "drop"
  )

save(performance_summary, file = "C:/Users/kcluv/OneDrive/Documents/Loyola/2026 Fall/STAT321/Homework/Project/Sudoku v2/performance_summary.RData")

performance_table <- performance_summary %>%
  gt() %>%
  tab_header(
    title = "Sudoku Solver Performance Summary",
    subtitle = "Success rate and runtime across difficulty levels"
  ) %>%
  cols_label(
    difficulty = "Empty Cells",
    algorithm = "Algorithm",
    success_rate = "Success Rate (%)",
    avg_runtime = "Average Runtime (sec)",
    sd_runtime = "Runtime SD (sec)"
  ) %>%
  fmt_number(
    columns = success_rate,
    decimals = 1
  ) %>%
  fmt_number(
    columns = c(avg_runtime, sd_runtime),
    decimals = 5
  ) %>%
  cols_align(
    align = "center",
    columns = everything()
  )

performance_table
   
     # Computational Effect
     effort_summary <- simulation_results %>%
       group_by(difficulty, algorithm) %>%
       summarise(
         avg_candidates = mean(candidate_attempts, na.rm = TRUE),
         avg_checks = mean(validity_checks, na.rm = TRUE),
         avg_backtracks = mean(backtracks, na.rm = TRUE),
         avg_recursive_calls = mean(recursive_calls, na.rm = TRUE),
         avg_iterations = mean(iterations, na.rm = TRUE),
         avg_accepted_moves = mean(accepted_moves, na.rm = TRUE),
         avg_best_energy = mean(best_energy, na.rm = TRUE),
         .groups = "drop"
       )
     
     effort_summary
     save(effort_summary, file = "C:/Users/kcluv/OneDrive/Documents/Loyola/2026 Fall/STAT321/Homework/Project/Sudoku v2/effort_summary.RData")
     
     effort_backtracking_table <- effort_summary %>%
       filter(algorithm != "Annealing") %>%
       select(
         difficulty,
         algorithm,
         avg_candidates,
         avg_checks,
         avg_backtracks,
         avg_recursive_calls
       ) %>%
       gt() %>%
       tab_header(
         title = "Computational Effort: Standard vs. MRV",
         subtitle = "Average computational effort across difficulty levels"
       ) %>%
       cols_label(
         difficulty = "Empty Cells",
         algorithm = "Algorithm",
         avg_candidates = "Candidate Attempts",
         avg_checks = "Validity Checks",
         avg_backtracks = "Backtracks",
         avg_recursive_calls = "Recursive Calls"
       ) %>%
       fmt_number(
         columns = where(is.numeric),
         decimals = 2
       ) %>%
       cols_align(
         align = "center",
         columns = everything()
       )
     
     effort_backtracking_table
     
     effort_annealing_table <- effort_summary %>%
       filter(algorithm == "Annealing") %>%
       select(
         difficulty,
         avg_iterations,
         avg_accepted_moves,
         avg_best_energy
       ) %>%
       gt() %>%
       tab_header(
         title = "Computational Effort: Simulated Annealing",
         subtitle = "Average iterations, accepted moves, and energy"
       ) %>%
       cols_label(
         difficulty = "Empty Cells",
         avg_iterations = "Average Iterations",
         avg_accepted_moves = "Accepted Moves",
         avg_best_energy = "Average Best Energy"
       ) %>%
       fmt_number(
         columns = where(is.numeric),
         decimals = 2
       ) %>%
       cols_align(
         align = "center",
         columns = everything()
       )
     
     effort_annealing_table
     
     # How does the success rate compare across difficulty levels?
       
       
     # Success Rate by Difficulty
     ggplot(performance_summary,
            aes(x = difficulty,
                y = success_rate,
                color = algorithm,
                group = algorithm)) +
       
       geom_line(linewidth = 1) +
       geom_point(size = 3) +
       
       scale_y_continuous(
         limits = c(0, 100),
         breaks = seq(0, 100, 20)
       ) +
       
       labs(
         title = "Sudoku Solver Success Rate by Difficulty",
         x = "Number of Empty Cells",
         y = "Success Rate (%)",
         color = "Algorithm"
       ) +
       
       theme_minimal(base_size = 12)
     
    # How long does each algorithm take to solve a puzzle?
       
       
     # Average Runtime by Difficulty
     ggplot(performance_summary,
            aes(x = difficulty,
                y = avg_runtime,
                color = algorithm,
                group = algorithm)) +
       
       geom_line(linewidth = 1) +
       geom_point(size = 3) +
       
       scale_y_log10() +
       
       labs(
         title = "Average Runtime by Sudoku Difficulty",
         x = "Number of Empty Cells",
         y = "Average Runtime (Seconds, Log Scale)",
         color = "Algorithm"
       ) +
       
       theme_minimal(base_size = 12)
     
     # How do validity checks and backtracking compare between Standard Backtracking and MRV?
       
        
     # Average Validity Checks
     ggplot(effort_summary,
            aes(x = difficulty,
                y = avg_checks,
                color = algorithm,
                group = algorithm)) +
       
       geom_line(linewidth = 1) +
       geom_point(size = 3) +
       
       labs(
         title = "Average Validity Checks by Difficulty",
         x = "Number of Empty Cells",
         y = "Average Validity Checks",
         color = "Algorithm"
       ) +
       
       theme_minimal(base_size = 12)
     
    # Average Backtracks
     
      
     ggplot(effort_summary,
            aes(x = difficulty,
                y = avg_backtracks,
                color = algorithm,
                group = algorithm)) +
       
       geom_line(linewidth = 1) +
       geom_point(size = 3) +
       
       labs(
         title = "Average Backtracks by Difficulty",
         x = "Number of Empty Cells",
         y = "Average Backtracks",
         color = "Algorithm"
       ) +
       
       theme_minimal(base_size = 12)
     
     #How do Simulated Annealing's average iteration attempt and energy change across difficulty levels?

 
# Simulated Annealing
annealing_summary <- simulation_results %>%
  filter(algorithm == "Annealing") %>%
  group_by(difficulty) %>%
  summarise(
    success_rate = mean(solved) * 100,
    avg_iterations = mean(iterations, na.rm = TRUE),
    avg_accepted_moves = mean(accepted_moves, na.rm = TRUE),
    avg_best_energy = mean(best_energy, na.rm = TRUE),
    .groups = "drop"
  )

save(annealing_summary, file = "C:/Users/kcluv/OneDrive/Documents/Loyola/2026 Fall/STAT321/Homework/Project/Sudoku v2/annealing_summary.RData")


#Average Iterations

 
ggplot(annealing_summary,
       aes(x = difficulty, y = avg_iterations,
           group = 1)) +
  
  geom_line(color = "steelblue", linewidth = 1) +
  geom_point(color = "steelblue", size = 3) +
  
  labs(
    title = "Simulated Annealing: Average Iterations",
    x = "Number of Empty Cells",
    y = "Average Iterations"
  ) +
  
  theme_minimal(base_size = 12)

# Average Best Energy

 
ggplot(annealing_summary,
       aes(x = difficulty, y = avg_best_energy,
           group = 1)) +
  
  geom_line(color = "firebrick", linewidth = 1) +
  geom_point(color = "firebrick", size = 3) +
  
  labs(
    title = "Simulated Annealing: Average Best Energy",
    x = "Number of Empty Cells",
    y = "Average Best Energy"
  ) +
  
  theme_minimal(base_size = 12)

