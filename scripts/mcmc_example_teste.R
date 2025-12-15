#mcmc test script
library(Rcpp)
library(RcppArmadillo)
library(RcppThread)
library(dplyr)
library(tidyr)
library(ggplot2)

# Read in your data
mixture.dat <- read.table("mixture.dat", header = TRUE)
y <- mixture.dat$y

# Create a data frame for the mixture density
x <- seq(5, 14, by = 0.01)
d <- 0.7 * dnorm(x, 7, 0.5) + 0.3 * dnorm(x, 10, 0.5)
density_df <- data.frame(x = x, density = d)

# Plot using ggplot2
mixture_dense <- ggplot() +
  geom_histogram(aes(x = y, y = ..density..), bins = 20, fill = "lightgreen", color = "black") +
  geom_line(data = density_df, aes(x = x, y = density), color = "darkgreen", size = 0.75) +
  labs(
    title = "Histogram of Mixture Data",
    y = "Density",
    x = "y"
  ) +
  theme_minimal()
ggsave("mixture_dense.pdf",mixture_dense)

sourceCpp("unparallelized_mcmc.cpp")

mean_sd <- function(x){
  avg <- mean(x)
  std <- sd(x)
  
  paste0(round(avg,4),"(",round(std,4),")")
}

gelman_rubin <- function(chains) {
  # chains: matrix or data frame with each column = one chain
  chains <- as.matrix(chains)
  
  m <- ncol(chains)  # number of chains
  n <- nrow(chains)  # samples per chain
  
  # Means per chain
  chain_means <- colMeans(chains)
  
  # Overall mean
  grand_mean <- mean(chain_means)
  
  # Between-chain variance B
  B <- n * var(chain_means)
  
  # Within-chain variance W
  W <- mean(apply(chains, 2, var))
  
  # Estimate of marginal posterior variance
  var_hat <- ((n - 1) / n) * W + (1 / n) * B
  
  # Potential scale reduction factor (R-hat)
  R_hat <- sqrt(var_hat / W)
  
  return(R_hat)
}

niters <- 10000
init_delta <- rbeta(1,1,1)
data <- read.table("mixture.dat",header = T)

samples <- mcmc_rcpp(niters, init_delta = init_delta, data$y) %>%
  data.frame()

mean(samples$accept)
mean(samples$delta)

#collecting lots of samples for comparisons
cpp_samps <- matrix(nrow=9001,ncol=100)
cpp_accept <- matrix(nrow=100,ncol=1)
cpp_runtimes <- matrix(nrow=100,ncol=1)

cpp_overall_time_start <- Sys.time()
for(i in 1:100){
  start_time <- Sys.time()
  delta <- rbeta(1,1,1)
  temp_data <- mcmc_rcpp(niters,delta, data$y)
  end_time <- Sys.time()
  
  #burn in
  temp_delta  <- temp_data[[1]][1001:10001]
  temp_accept <- temp_data[[2]][1001:10001]
  
  #store samples (after burn in)
  cpp_samps[,i] <- temp_delta
  cpp_accept[i] <- mean(temp_accept)
  cpp_runtimes[i] <- as.numeric(difftime(end_time,start_time,units = "secs"))
}
cpp_overall_time_end <- Sys.time()
cpp_overall_time <- as.numeric(difftime(cpp_overall_time_end,cpp_overall_time_start,units="secs"))
#compile results
#avg runtime 
cpp_run <- mean_sd(cpp_runtimes)
#avg_acceptance ratio
cpp_accepts <- mean_sd(cpp_accept)
#gelman rubin stat
cpp_gr <- round(gelman_rubin(cpp_samps),4)

#trace plot
cpp_trace <- samples %>% 
  ggplot(aes(x=1:10001,y=delta))+
  geom_line()+
  labs(
    x="Iterations",
    y=expression(delta^{(t)}),
    title = expression("Sample Path of "*delta^{(t)}*" in Rcpp")
  )+
  theme_minimal()


#author's R mcmc implementation -----------------------------------------------

data <- read.table("mixture.dat",header = T)
y <- data$y

## INITIAL VALUES
n = 10000
x.val1 = NULL
accept = NULL
set.seed(0)

## FUNCTIONS
f = function(x){prod(x*dnorm(y,7,0.5) + (1-x)*dnorm(y,10,0.5))}
R = function(xt,x){f(x)*g(xt)/(f(xt)*g(x))}

## MAIN
# BETA(1,1) PROPOSAL DENSITY
g = function(x){dbeta(x,1,1)}
x.val1[1] = rbeta(1,1,1)
accept[1] = 0
for(i in 1:n){
  xt = x.val1[i]
  x = rbeta(1,1,1)
  p = min(R(xt,x),1)
  d = rbinom(1,1,p)
  x.val1[i+1] = x*d + xt*(1-d)
  if(x.val1[i+1]!=x.val1[i]){
    accept[i+1] = 1
  } else {
    accept[i+1] = 0
  }
}

#store values in data frame for comparability
authors_mcmc <- data.frame(
  delta = x.val1,
  accept = accept
)

#make trace plot
#trace plot
authors_trace <- authors_mcmc %>% 
  ggplot(aes(x=1:10001,y=delta))+
  geom_line()+
  labs(
    x="Iterations",
    y=expression(delta^{(t)}),
    title = expression("Sample Path of "*delta^{(t)}*" in R")
  )+
  theme_minimal()

#eval across several chains to determine average run time and mixing 
r_samps <- matrix(nrow=9001,ncol=100)
r_accept <- matrix(nrow=100,ncol=1)
r_runtimes <- matrix(nrow=100,ncol=1)

r_start <- Sys.time()
for(i in 1:100){
  start_time <- Sys.time()
    x.val1 <- NULL
    x.val1[1] <- rbeta(1,1,1)
    accept <- NULL
    accept[1] <- 0
    
  for(j in 1:10001){
      xt = x.val1[j]
      x = rbeta(1,1,1)
      p = min(R(xt,x),1)
      d = rbinom(1,1,p)
      x.val1[j+1] = x*d + xt*(1-d)
      if(x.val1[j+1]!=x.val1[j]){
        accept[j+1] = 1
      } else {
        accept[j+1] = 0
      }
  }
    end_time <- Sys.time()
    #peform burn in
    #burn in
    temp_delta  <- x.val1[1001:10001]
    temp_accept <- accept[1001:10001]
    
    #store samples (after burn in)
    r_samps[,i] <- temp_delta
    r_accept[i] <- mean(temp_accept)
    r_runtimes[i] <- as.numeric(difftime(end_time,start_time,units = "secs"))
}
r_end <- Sys.time()
r_overall_time <- as.numeric(difftime(r_end,r_start,units = "secs"))

#compile results
#avg runtime 
r_run <- mean_sd(r_runtimes)
#avg_acceptance ratio
r_accepts <- mean_sd(r_accept)
#gelman rubin stat
r_gr <- round(gelman_rubin(r_samps),4)


# parallelized thread attempt ---------------------------------------------
sourceCpp("parallel_mcmc.cpp")

data <- read.table("mixture.dat",header = T)
y <- data$y

init_deltas <- runif(4)
thread_start <- Sys.time()
output <- parallel_mcmc(y,
                        c(0,0.25,.5,.75),
                        4,
                        10000,
                        100,
                        1000)
thread_end <- Sys.time()
thread_overall_time <- as.numeric(difftime(thread_end, thread_start,units = "secs"))
#return some stats
thread_accepts <- mean_sd(output$acceptance_rates)

thread_samps <- do.call(cbind,output$samples)
thread_gr <- gelman_rubin(thread_samps)

chains <- as.data.frame(output$samples)

long_df <- chains %>%
  mutate(iter = row_number()) %>% 
  pivot_longer(
    cols = starts_with("Chain_"),
    names_to = "Chain",
    values_to = "value"
  )

start_iter <- 1050
target_iter <- 1100
end_iter <- start_iter + 100

zoomed_in <- ggplot(long_df %>% filter(iter >= start_iter, iter <= end_iter),
       aes(x = iter, y = value, color = Chain)) +
  geom_line() + 
  scale_color_manual(values = c(
    "Chain_1" = "#006400",  # dark green
    "Chain_2" = "lightgreen"  # forest green
  )) +
  labs(
    title = paste0("Zoomed-in Traceplot (Iterations ", start_iter, "–", end_iter, ")"),
    x = "Iteration",
    y = expression(delta^{(t)})
  ) +
  theme_minimal()
ggsave("zoomed_in.pdf",zoomed_in)

#make trace plots
parallel_trace <- long_df %>% 
  ggplot(aes(x=iter,y=value,color=Chain,group=Chain))+
  geom_line()+
  geom_vline(xintercept=1000,color="#D9782D")+
  scale_color_manual(values = c(
    "Chain_1" = "#006400",  # dark green
    "Chain_2" = "#228B22",  # forest green
    "Chain_3" = "#32CD32",  # lime green
    "Chain_4" = "lightgreen"   # lighter green
  ))+
  labs(
    x="Iterations",
    y=expression(delta^{(t)}),
    title = expression("Sample Paths of "*delta^{(t)}*" Across Parallel Chains")
  )+
  theme_minimal()
ggsave("parallel_trace.pdf",parallel_trace)

library(patchwork)
patch_trace <- authors_trace/cpp_trace/parallel_trace

