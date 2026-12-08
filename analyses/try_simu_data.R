## Started 02 December 2026
## By Ken

## Simulate germination data with highly varying temperature data without temporal patterns

# housekeeping
rm(list=ls()) 
options(stringsAsFactors = FALSE)

if(length(grep("Ken", getwd())) > 0){
  setwd("/Users/Ken Michiko Samson/Documents/Temporal Ecology Lab/morasoilinoculation/analyses")
} else if(length(grep("jaslyn", getwd())) > 0){
  setwd("/Users/jasly/Git/morasoilinoculation/analyses")
}

library(logitnorm)

#stan
library(rstan)
rstan_options(auto_write = TRUE)
options(mc.cores = parallel::detectCores())
parallel:::setDefaultClusterOptions(setup_strategy = "sequential")

# modeling functions
surv_func <- function(psi, psi0, sigma){
  surv <- rep(NA, length(psi))
  for(i in 1:length(psi)){
    surv[i] <- (1 + exp(-psi0 / sigma)) * exp(-(psi[i] - psi0) / sigma) / (1 + exp(- (psi[i] - psi0) / sigma))
  }
  return(surv)
}

seed_thresh_dist <- function(psi, psi0, sigma){
  density <- rep(NA, length(psi))
  for(i in 1:length(psi)){
    # density[i] <- (1 + exp(-psi0 / sigma)) * exp(- (psi[i] - psi0) / sigma) / (sigma * (1 + exp(- (psi[i] - psi0) / sigma)) ^ 2)
    density[i] <- (1 + exp(-psi0 / sigma)) * dlogis(psi[i], psi0, sigma)
  }
  return(density)
}

inv_surv_func <- function(prob, psi0, sigma){
  inv_surv <- rep(NA, length(prob))
  for(i in 1:length(prob)){
    inv_surv[i] <- psi0 + sigma * log( (1 + (exp(-psi0 / sigma)) - prob[i]) / prob[i])
  }
  return(inv_surv)
}

# simulate conditions
N_species <- 3
num_soil_types <- rep(2, times = N_species)
num_inoc_levels <- rep(rep(3, length(num_soil_types)), times = num_soil_types)

N_soils <- sum(num_inoc_levels)
N_exp <- sum(num_inoc_levels)
num_seeds <- ceiling(runif(N_exp, 150, 195))
num_obs <- rep(43, N_exp)
obs_start_idxs <- cumsum(num_obs) - num_obs + 1
obs <- rep(ceiling(seq(1, 350, length.out = 43)), N_exp)

sp_id <- rep(1:3, times = rep(6, 3))
soil_id <- rep(rep(c(1,2), times = rep(3, 2)), 3)
inoc_id <- rep(1:6, 3)
sp_soil_inoc_id <- 1:N_exp

init_germ <- rlogitnorm(N_species, 1.5, 0.3)
decay <- rlnorm(N_exp, 5, 0.2)

forc <- rlogitnorm(N_exp, 0, 1)
psi0 <- rlnorm(N_species, 4, 0.2)
sigma <- rlnorm(N_species, 1, 1)

germ <- rep(0, length(obs))

for(i in 1:N_exp){
  exp_sp <- sp_id[i]
  exp_soil <- sp_soil_inoc_id[i]
  exp_obs <- obs[obs_start_idxs[i]:(obs_start_idxs[i] + num_obs[i] - 1)]
  
  exp_germblt <- init_germ[exp_sp] * exp(-log(2) * c(1:max(exp_obs)) / decay[exp_soil])
  exp_haz <- forc[exp_soil] * c(1:max(exp_obs))
  
  seed_germblt <- runif(num_seeds[i], 0, 1)
  seed_germ <- inv_surv_func(runif(num_seeds[i], 0, 1), psi0[exp_sp], sigma[exp_sp])
  
  for(s in 1:num_seeds[i]){
    reached <- which(seed_germ[s] <= exp_haz)
    if(length(reached) == 0){
      next
    }
    day <- reached[1]
    if(seed_germblt[s] < exp_germblt[day]){
      germ[sum(num_obs[0:(i-1)]) + which((exp_obs - day) > 0)[1]] <- 
        germ[sum(num_obs[0:(i-1)]) + which((exp_obs - day) > 0)[1]] + 1
    }
  }
}

pdf("figures/simu_data.pdf", height = 6, width = 8)
par(mfrow = c(2, 2))
for(i in 1:N_exp){
  exp_sp <- sp_id[i]
  exp_soil <- sp_soil_inoc_id[i]
  exp_obs <- obs[obs_start_idxs[i]:(obs_start_idxs[i] + num_obs[i] - 1)]
  exp_germ <- germ[obs_start_idxs[i]:(obs_start_idxs[i] + num_obs[i] - 1)]
  
  exp_germblt <- init_germ[exp_sp] * exp(-log(2) * c(1:max(exp_obs)) / decay[exp_soil])
  exp_haz <- forc[exp_soil] * c(1:max(exp_obs))
  
  cum_per_germ <- cumsum(exp_germ) / num_seeds[i] * 100
  
  haz_range <- seq(0, 100, length.out = 100)
  seed_dist <- seed_thresh_dist(haz_range, psi0[exp_sp], sigma[exp_sp])
  
  plot(x = NULL,
       y = NULL,
       xlim = c(0, max(exp_obs)),
       ylim = c(0, 100),
       xlab = "Day of experiment",
       ylab = "Germinability (%)")
  
  points(1:max(exp_obs), exp_germblt * 100)
  
  plot(x = NULL,
       y = NULL,
       xlim = c(0, max(exp_obs)),
       ylim = c(0, 100),
       xlab = "Day of experiment",
       ylab = "Cumulative percent germination (%)")
  
  points(exp_obs, cum_per_germ)
  
  plot(x = NULL,
       y = NULL,
       xlim = c(0, max(exp_obs)),
       ylim = c(0, max(exp_haz)),
       xlab = "Day of experiment",
       ylab = "Hazard")
  
  points(1:max(exp_obs), exp_haz)
  
  plot(x = NULL,
       y = NULL,
       xlim = c(0, max(haz_range)),
       ylim = c(0, max(seed_dist)),
       xlab = "Hazard",
       ylab = "Density")

  points(haz_range, seed_dist)
}
dev.off()

data <- list("N_species" = N_species,
             "N_soils" = N_exp,
             "N_exps" = N_exp,
             "species" = sp_id,
             "soils" = sp_soil_inoc_id,
             "N_obs" = sum(num_obs),
             "num_seeds" = num_seeds,
             "num_obs" = num_obs,
             "obs_start_idxs" = cumsum(num_obs) - num_obs + 1,
             "obs" = obs,
             "germs" = germ)

inits <- function(chain_id){
  return(list("logit_init_germblt" = as.array(rnorm(N_species, 1.5, 0.3)),
              "log_decay" = as.array(rnorm(N_soils, 5, 0.2)),
              "logit_daily_forc" = as.array(rnorm(N_soils, 0, 1)),
              "log_Psi0" = as.array(rnorm(N_species, 4, 0.2)),
              "log_sigma" = as.array(rnorm(N_species, 1, 1))))
}

# sink(file = "simu_data.txt")
fit <- stan(file = "stan/soil_diff.stan",
            data = data, init = inits, seed = 8838184,
            warmup = 1000, iter = 2000, chains = 4, refresh = 500)
# sink(file = NULL)

saveRDS(data, "output/simu_data.rds")
saveRDS(fit, "output/fit_simu_data.rds")
