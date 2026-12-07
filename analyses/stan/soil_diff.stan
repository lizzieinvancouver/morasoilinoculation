// Started 03 December 2026
// By Ken

// 

functions {
  vector survival_function(vector psi, real psi0, real sigma){
    return (1 + exp(-psi0 ./ sigma)) .* exp(-(psi - psi0) ./ sigma) ./ (1 + exp(- (psi - psi0) ./ sigma));
    // return (1 + exp(-psi0 / sigma)) * exp(-(psi - psi0) / sigma) / (sigma * (1 + exp(-(psi - psi0) / sigma)));
    // return 1 / (1 + exp(sigma * (psi - psi0)));
  }
  
  real inverse_survival_function(real prob, real psi0, real sigma){
    return psi0 + sigma .* log( (1 + exp(-psi0 / sigma) - prob) ./ prob);
  }
}

data {
  int<lower=1> N_species;
  int<lower=1> N_soils;
  int<lower=1> N_exps;
  
  array[N_exps] int<lower=1, upper=N_species> species;
  array[N_exps] int<lower=1, upper=N_soils> soils;
  
  int<lower=1> N_obs;
  array[N_exps] int<lower=1> num_seeds;
  array[N_exps] int<lower=1> num_obs;
  array[N_exps] int<lower=1, upper=N_obs> obs_start_idxs;
  array[N_obs] int<lower=1> obs;
  array[N_obs] int<lower=0> germs;
}

parameters {
  // Germinability parameters
  array[N_species] real logit_init_germblt;
  array[N_soils] real log_decay;
  
  // Germination parameters
  array[N_soils] real logit_daily_forc;
  array[N_species] real log_Psi0;
  array[N_species] real log_sigma;
}

transformed parameters {
  array[N_species] real init_germblt = inv_logit(logit_init_germblt);
  array[N_soils] real decay = exp(log_decay);
  
  array[N_soils] real daily_forc = inv_logit(logit_daily_forc);
  array[N_species] real Psi0 = exp(log_Psi0);
  array[N_species] real sigma = exp(log_sigma);
}

model {
  logit_init_germblt ~ normal(1.5, 0.3);
  log_decay ~ normal(5, 0.2);
  
  logit_daily_forc ~ normal(0, 1);
  log_Psi0 ~ normal(4, 0.2);
  log_sigma ~ normal(1, 1);
  
  for(exp in 1:N_exps){
    // print("Experiment ", exp, " Target: ", target());
    int exp_sp = species[exp];
    int exp_soil = soils[exp];
    
    real exp_init_germblt = init_germblt[exp_sp];
    real exp_decay = decay[exp_soil];
    real exp_daily_forc = daily_forc[exp_soil];
    real exp_Psi0 = Psi0[exp_sp];
    real exp_sigma = sigma[exp_sp];
    
    int exp_obs_start_idx = obs_start_idxs[exp];
    int exp_obs_end_idx = exp_obs_start_idx + num_obs[exp] - 1;
    
    vector[num_obs[exp]] exp_obs = to_vector(obs[exp_obs_start_idx:exp_obs_end_idx]);
    vector[num_obs[exp]] exp_germs = to_vector(germs[exp_obs_start_idx:exp_obs_end_idx]);
    
    vector[num_obs[exp]] exp_germblt = exp_init_germblt * exp(-log(2) * exp_obs / exp_decay);
    vector[num_obs[exp]] exp_log_germblt = log_inv_logit(logit_init_germblt[exp_sp]) - (log(2) * exp_obs / exp_decay);
    vector[num_obs[exp]] exp_haz = exp_daily_forc * exp_obs;
    vector[num_obs[exp]] exp_surv = survival_function(exp_haz, exp_Psi0, exp_sigma);
    
    // print("Experiment ", exp, " Germinability: ", exp_germblt);
    // print("Experiment ", exp, " Log Germinability: ", exp_germblt);
    // print("Experiment ", exp, " Hazard: ", exp_haz);
    // print("Experiment ", exp, " Survival: ", exp_surv);
    
    target += exp_germs[1] * (log_inv_logit(logit_init_germblt[exp_sp]) + log1m(exp_surv[1]));
    // print("Experiment ", exp, " Target: ", target());
    
    if(num_obs[exp] > 1){
      for(ob in 2:num_obs[exp]){
        target += exp_germs[ob] * (log(exp_germblt[ob]) + log(exp_surv[ob - 1] - exp_surv[ob]));
        // print("Experiment ", exp, " Target: ", target());
      }
    }
    
    target += (num_seeds[exp] - sum(exp_germs)) * log((1 - exp_germblt[num_obs[exp]]) + (exp_germblt[num_obs[exp]] * exp_surv[num_obs[exp]]));
    // print("Experiment ", exp, " Target: ", target());
  }
}

generated quantities{
  array[N_obs] int germs_pred;
  
  for(exp in 1:N_exps){
    int exp_sp = species[exp];
    int exp_soil = soils[exp];
    
    real exp_init_germblt = init_germblt[exp_sp];
    real exp_decay = decay[exp_soil];
    real exp_daily_forc = daily_forc[exp_soil];
    real exp_Psi0 = Psi0[exp_sp];
    real exp_sigma = sigma[exp_sp];
    
    int exp_obs_start_idx = obs_start_idxs[exp];
    int exp_obs_end_idx = exp_obs_start_idx + num_obs[exp] - 1;
    int days = obs[exp_obs_end_idx];
    
    vector[num_obs[exp]] exp_obs = to_vector(obs[exp_obs_start_idx:exp_obs_end_idx]);
    vector[days] exp_obs_pred;
    for(i in 1:days){
      exp_obs_pred[i] = i;
    }
    
    vector[days] exp_germblt = exp_init_germblt * exp(-log(2) * exp_obs_pred / exp_decay);
    vector[days] exp_haz = exp_daily_forc * exp_obs_pred;
    vector[days] exp_surv = survival_function(exp_obs_pred, exp_Psi0, exp_sigma);
    
    for(seed in 1:num_seeds[exp]){
      real seed_germblt = uniform_rng(0, 1);
      real seed_germ = uniform_rng(0, 1);
      real thresh_haz = inverse_survival_function(seed_germ, exp_Psi0, exp_sigma);
      int reach_thresh_day = -1;
      
      for(day in 1:days){
        if(thresh_haz <= exp_haz[day]){
          reach_thresh_day = day;
          break;
        }
      }
      
      if(reach_thresh_day == -1){
        continue;
      }
      
      if(seed_germ < exp_germblt[reach_thresh_day]){
        for(ob in 1:days){
          if(reach_thresh_day <= exp_obs[ob]){
            germs_pred[exp_obs_start_idx + ob - 1] = germs_pred[exp_obs_start_idx + ob - 1] + 1;
            break;
          }
        }
      }
    }
  }
}
