#simulate monopoly parallel r

library(R6)
library(doParallel)
library(foreach)
source("./src/monopoly_implementation.R")
simulate_monopoly_parallel_r <- function(n_games,
                                         player_names,
                                         n_rounds,
                                         n_threads = parallel::detectCores()){
  #make parallel backend
  cl <- makeCluster(n_threads,)
  registerDoParallel(cl)
  
  clusterExport(cl, varlist = c("Game","Player","Board",
                                "advance_to_boardwalk","advance_to_go",
                                "advance_to_illinois_ave","advance_to_st_charles_place",
                                "advance_to_the_nearest_railroad","advance_to_the_nearest_utility",
                                "go_back_three_spaces","go_to_jail",
                                "take_a_trip_to_reading_railroad"),envir = .GlobalEnv)
  
  #run games in parallel and save values
  results <- foreach(i=1:n_games,.packages="R6")%dopar%{
    game <- Game$new(player_names)
    game$run_and_collect(n_rounds)
  }
  
  #shut down cluster
  stopCluster(cl)
  
  #aggregate results
  # Aggregate results
  n_spaces <- length(results[[1]]$land_counts)
  
  land_matrix <- matrix(0, nrow = n_games, ncol = n_spaces)
  mean_land <- numeric(n_spaces)
  runtimes <- numeric(n_games)
  
  for (i in seq_len(n_games)) {
    land_matrix[i, ] <- results[[i]]$land_counts
    mean_land <- mean_land + results[[i]]$land_counts
    runtimes[i] <- results[[i]]$runtime
  }
  
  mean_land <- mean_land / (n_games*length(player_names))
  
  # Return aggregated results
  list(
    land_counts = land_matrix,
    mean_land_prob = mean_land,
    runtimes = runtimes
  )
}
 
simulate_monopoly_r <- function(player_names,seed = 1234,n_rounds){
  #create new game
  game <- Game$new(player_names)
  
  #return game stats
  set.seed(seed = seed)
  return(game$run_and_collect(n_rounds))
 
} 


