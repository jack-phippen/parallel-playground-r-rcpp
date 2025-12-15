###monopoly example tester

#from R
source("./src/monopoly_implementation.R")
source("./R/simulate_monopoly_r.R")

game <- Game$new(c("one","two","three","four"))
r_sim <- game$run_and_collect()

rstart <- Sys.time()
r_parallel_sim <- simulate_monopoly_parallel_r(100000,
                                               c("one","two","three","four"),
                                               100,
                                               10)
rend <- Sys.time()
r_runtime <- as.numeric(difftime(rend,rstart,units="secs"))

library(dplyr)
library(Rcpp)
library(RcppArmadillo)
library(RcppThread)

sourceCpp("./src/monopoly.cpp")
cpp_sim <- simulate_monopoly_cpp(c("one","two","three","four"),
                             ".src/board.csv",
                             1234)
sum(cpp_sim$land_counts)
max(cpp_sim$land_counts)

RcppThread::detectCores() #i show 16 cores
start <- Sys.time()
cpp_parallel_sim <- simulate_monopoly_parallel(100000,
                                               10,
                                               "board.csv",
                                               c("one","two","three","four",
                                                 "five","six","seven","eight"))
end <- Sys.time()
runtime <- as.numeric(difftime(end,start,units = "secs"))

mean(cpp_parallel_sim$runtimes)


#make some plots
results <- data.frame(
  id = 0:39,
  space_names = c("Go","Mediterranean Ave","Community Chest","Baltic Ave","Income Tax",
                    "Reading Railroad","Oriental Ave","Chance","Vermont Ave","Connecticut Ave",
                    "Jail","St. Charles Place","Electric Company","States Ave","Virginia Ave",
                    "Pennsylvania Railroad","St. James Place","Community Chest","Tennessee Ave",
                    "New York Ave","Free Parking","Kentucky Ave","Chance","Indiana Ave",
                    "Illinois Ave","B. & O. Railroad","Atlantic Ave","Ventnor Ave","Water Works",
                    "Marvin Gardens","Go To Jail","Pacific Ave","North Carolina Ave",
                    "Community Chest","Pennsylvania Ave","Short Line","Chance",
                    "Park Place","Luxury Tax","Boardwalk"),
  type =c(
    "Start","Property","Community Chest","Property","Income Tax","Railroad",
    "Property","Chance","Property","Property","Jail","Property","Utility",
    "Property","Property","Railroad","Property","Community Chest","Property",
    "Property","Free Parking","Property","Chance","Property","Property",
    "Railroad","Property","Property","Utility","Property","Go To Jail",
    "Property","Property","Community Chest","Property","Railroad","Chance",
    "Property","Income Tax","Property"
  ),
  long_run_prob = cpp_parallel_sim$mean_land_prob
)

library(tidyverse)

# Maintain board order
results$space_names_factor <- factor(
  paste0(results$id, "_", results$space_names),
  levels = paste0(results$id, "_", results$space_names)[order(results$id)]
)

# Choose which spaces to label
key_spaces <- c("Illinois Ave", "Go", "Jail", "Boardwalk", "Park Place")

# Custom colors for each space type
type_colors <- c(
  "Property"         = "#c7e9c0",
  "Railroad"         = "#a1d99b",
  "Utility"          = "#74c476",
  "Chance"           = "#41ab5d",
  "Community Chest"  = "#238b45",
  "Income Tax"       = "#006d2c",
  "Free Parking"     = "#c7e9c0",
  "Start"            = "#a1d99b",
  "Go To Jail"       = "#00441b",
  "Jail"             = "#002b13"   # darkest
)

p <- ggplot(results, aes(
  x = space_names_factor,
  y = long_run_prob,
  fill = type
)) +
  geom_col() +
  geom_text(
    aes(label = ifelse(space_names %in% key_spaces,
                       round(long_run_prob, 3),
                       "")),
    vjust = -0.25,
    size = 3
  ) +
  scale_fill_manual(values = type_colors) +
  scale_x_discrete(labels = results$space_names) +
  labs(
    title = "Simulated Long Run Probability Colored by Space Type",
    x = "Board Position",
    y = "Simulated Long Run Probability",
    fill = "Space Type"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 90, vjust = 0.5),
    plot.margin = margin(10, 20, 10, 10)
  )

ggsave(
  filename = "monopoly_landings.pdf",
  plot = p,
  width = 12,
  height = 6
)

mean_sd <- function(x){
  avg <- mean(x)
  std <- sd(x)
  
  paste0("Avg: ",round(avg,6)," (SD: ",round(std,6),")")
}

mean_sd(r_parallel_sim$runtimes)
mean_sd(cpp_parallel_sim$runtimes)

n_spaces <- 40
n_games <- 100

land_matrix <- matrix(0, nrow = n_games, ncol = n_spaces)
mean_land <- numeric(n_spaces)
runtimes <- numeric(n_games)

serialRstart <- Sys.time() 
for (i in seq_len(n_games)) {
  game <- Game$new(c("1","2","3","4"))
  result <- game$run_and_collect()
  land_matrix[i, ] <- result$land_counts
  mean_land <- mean_land + result$land_counts
  runtimes[i] <- result$runtime
}
serialRend <- Sys.time()
serialR_time <- as.numeric(difftime(serialRend,serialRstart,"secs"))
mean_sd(runtimes)
