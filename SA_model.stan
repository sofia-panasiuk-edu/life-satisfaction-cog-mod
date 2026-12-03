// Adapted from the Single Accumulator Model (from Kang et at. 2023)

// Helper functions for the response and reaction-time likelihoods

functions {
  // Function #1: Inverse-Gaussian probability density function (PDF) first passage time density 
  // for the single-boundary Wiener process in the Kang et al (2023) single-accumulator model.
  // dt = decision time, alpha = decision boundary, drift = drift rate
  real invgauss_pd(real dt, real alpha, real drift) {
    real mu; 
    real lambda; 
    real term1; 
    real term2; 
    real term3; 
    real pdf;
    
    mu     = alpha / drift;
    lambda = alpha^2;
    term1 = sqrt(lambda / (2 * pi() * dt^3)); // note the sigma drops from (1) because within-trial noise is set to 1
    term2 = lambda * (dt - mu)^2;
    term3 = 2 * mu^2 * dt;
    
    pdf = term1 * exp(- term2 / term3);
    return pdf;
  }

  // Function #2: SA_Kang.stan also defines an inverse-Gaussian CDF; not included here because it wasn't used. 

  // Function #3: Log-likelihood of ordinal responses from the accumulator model (latent response formulation)
    //  resp: a vector of responses (response categories 1-5)
    //  vector alpha: loading of the continuous latent responses, assumed to be equal to unscaled boundaries
    //  vector nu: drift rate 
  real SA_resp_lpmf(array[] int resp, vector alpha, vector nu, vector tau) {
    int N = num_elements(alpha);
    // M response categories require M - 1 ordered cutpoints.
    int M = num_elements(tau) + 1; 
    // Temporary vector for each observation's response probability
    vector[N] prob;

    for (n in 1:N) {
      if (resp[n] == 1) {
        prob[n] = Phi(tau[1] - alpha[n] * nu[n]);
      } else if (resp[n] == M) {
        prob[n] = 1 - Phi(tau[M - 1] - alpha[n] * nu[n]);
      } else {
        prob[n] = Phi(tau[resp[n]] - alpha[n] * nu[n]) - Phi(tau[resp[n] - 1] - alpha[n] * nu[n]);
      }
      // Keep probabilities above zero so their logarithms remain finite.
        if(prob[n] < 1e-100){  // for numerical stability
        prob[n] = 1e-100;
        }
    }
    return sum(log(prob));
  }

  // Function #4: Log-likelihood of RTs using the inverse-Gaussian PDF.
    // log pdf of RTs of the single accumulator model (within-trial variability is fixed to 1)
    // rt: a vector of response times 
    // vector bdd: N scaled decision boundaries, sc * (gamma / a)
    // vector nu: N drift rate, abs(theta - b)
    // vector tp: N nondecision time for person p
  real SA_rt_lpdf(array[] real rt, vector bdd, vector nu, vector tp) {
    int N = num_elements(rt);
    vector[N] dens;

    for (n in 1:N) {
      real dt = rt[n] - tp[n];
      if(dt > 0){
        dens[n] = invgauss_pd(dt, bdd[n], nu[n]);
        if(dens[n] < 1e-100){   // for numerical stability
          dens[n] = 1e-100;
        }
      }else{
        dens[n] = 1e-100;
      }
    }
    return sum(log(dens));
  }
}

// Data for each valid participant-item observation
  // Note: Responses and RTs should be in long form
data {
  int<lower = 1> P;       // number of participants
  int<lower = 1> I;       // number of distinct items
  int<lower = 1> N;       // number of valid observations
  array[N] int<lower = 1, upper = 2> condition; // 1 = general, 2 = domain 
  array[N] int<lower = 1, upper = P> participant; // person index 
  array[N] int<lower = 1, upper = I> item; // item index 
  array[N] int<lower = 1, upper = 5> resp; // the number of response options (5)
  array[N] real<lower = 0> rt; // reaction time in seconds
  vector<lower = 0>[P] minRT; // participant-specific minimum RTs (upper bound for non-decision time parameters)
  int<lower = 1, upper = I> a_constraint; // an index for an item to put a constraint on a_i
}

// Parameters estimated by Stan
parameters {
  vector[2] theta_condition; // population drift parameter by condition
  vector[2] log_gamma_condition; // population log threshold parameter by condition
  
  // Four correlated participant effects: theta in both conditions, then log_gamma in both.
  matrix[P, 4] z_participant; // non-centered participant deviations
  vector<lower = 0>[4] omega_sd; // SDs ordered as theta conditions 1-2, then log_gamma conditions 1-2
  cholesky_factor_corr[4] L_R_participant; // correlations among participant deviations
  
  vector[I - 1] log_a_free; // log item time-pressure (inverse of item discrimination)
  vector[I] b; // item strength parameter
  
  real<lower = 0> sc; // boundary scaling parameters
  vector<lower = 0, upper = 1>[P] t0_rel; // // participant-specific baseline non-decision time as a fraction of minRT
  ordered[4] tau; // cutpoints for the five response categories
}

// Parameters derived from the estimates above
transformed parameters {
  // Participant level deviations
  matrix[P, 2] theta_participant; // participant drift parameters by condition
  matrix[P, 2] log_gamma_participant; // participant log-gamma parameters by condition
  matrix[P, 2] gamma_participant; // participant gamma parameters by condition
  // Condition level parameters
  vector[2] gamma_condition; // population gamma (exponentiated)
  vector[4] omega_sq; // variances ordered as theta conditions 1-2, then log_gamma conditions 1-2
  // Particant x condition value for each observation
  vector[N] theta; // drift parameter selected for each observation
  vector[N] gamma; // gamma parameter selected for each observation
  // Other parameters
  vector[I] a; // item discrimination
  vector[N] alpha; // decision boundary before scaling
  vector[N] bdd; // scaled decision boundary
  vector[N] nu; // signed response drift
  vector[N] nu_abs; // positive drift used in the RT likelihood
  vector[P] t0; // participant-specific non-decision time
  vector[N] tp; // non-decision time selected for each observation
  omega_sq = square(omega_sd); // making each sd into a variance 
  t0 = minRT .* t0_rel;

  // Add correlated participant deviations to condition-level parameters.
  for (p in 1:P) {
    vector[4] participant_effect =
      diag_pre_multiply(omega_sd, L_R_participant)
      * z_participant[p]';
    for (c in 1:2) {
      // The first two deviations apply to theta; the next two to log_gamma.
      theta_participant[p, c] =
        theta_condition[c] + participant_effect[c];
      log_gamma_participant[p, c] =
        log_gamma_condition[c] + participant_effect[c + 2];
      gamma_participant[p, c] =
        exp(log_gamma_participant[p, c]);
    }
  }

  // Convert the condition-level log-gamma parameters to the gamma scale (exponentiate)
  for (c in 1:2) {
    gamma_condition[c] = exp(log_gamma_condition[c]);
  }

  // Exponentiate free item parameters and fix the selected item's a to 1 for identifiability. 
  if (a_constraint == 1) {
    a[1] = 1;
    a[2:I] = exp(log_a_free);
  } else if (a_constraint == I) {
    a[1:(I - 1)] = exp(log_a_free);
    a[I] = 1;
  } else {
    a[1:(a_constraint - 1)] = exp(log_a_free[1:(a_constraint - 1)]);
    a[a_constraint] = 1;
    a[(a_constraint + 1):I] =
      exp(log_a_free[a_constraint:(I - 1)]);
  }

  // Select participant- and condition-specific values for each observation.
  for (n in 1:N) {
    tp[n] = t0[participant[n]];
    theta[n] = theta_participant[participant[n], condition[n]];
    gamma[n] = gamma_participant[participant[n], condition[n]];
    alpha[n] = gamma[n] / a[item[n]];
    bdd[n] = sc * alpha[n];
    nu[n] = theta[n] - b[item[n]];
    nu_abs[n] = abs(nu[n]); // drift rate for the Wiener process
  }
}

// Prior distributions
model {
  sc ~ uniform(0, 10);
  tau ~ uniform(-5, 5); 
  omega_sd ~ normal(0, 1);
  L_R_participant ~ lkj_corr_cholesky(1);

  theta_condition ~ std_normal();
  log_gamma_condition ~ std_normal();
  log_a_free ~ normal(0, 5);
  b ~ normal(0, 5);
  to_vector(z_participant) ~ std_normal(); // all participants have a participant deviation
  t0_rel ~ uniform(0, 1); // constrains non-decision time to be a fraction of minRT

  // Likelihood
  resp ~ SA_resp(alpha, nu, tau);
  rt ~ SA_rt(bdd, nu_abs, tp);
}

// Derived quantities saved with the posterior draws
generated quantities {
  real dev;
  corr_matrix[4] R_participant =
    multiply_lower_tri_self_transpose(L_R_participant);
  // Deviance from the joint response and reaction-time log-likelihoods.
  dev = -2 * SA_resp_lpmf(resp | alpha, nu, tau) -
    2 * SA_rt_lpdf(rt | bdd, nu_abs, tp);
}
