library(readr)
library(R2jags)
library(MASS)

data <- read_csv("ext_2025.csv")

data$Hospital <- factor(data$Hospital)
data$Sex <- factor(data$Sex)
data$Disease2 <- factor(data$Disease2)
admission_date <- as.numeric(scale(as.Date(data$Admission_date, format = "%Y-%m-%d")))

ages <- scale(data$Age)
genders <- ifelse(data$Sex == "Male", 1, 0)
diseases <- as.numeric(data$Disease2)
hospitals <- as.numeric(data$Hospital)


released <- ifelse(data$Outcome == "Recovered", 1, 0)
died <- ifelse(data$Outcome == "Deceased", 1, 0)
ongoing <- ifelse(data$Outcome == "Ongoing", 1, 0)

n <- nrow(data)
map_alive <- which(died == 0)
n_alive <- length(map_alive)


###########################
##### MCMC Estimation #####
###########################

# 1) Data To Input Processing
x1 <- ages
x2 <- genders
x3 <- diseases
x4 <- hospitals
mortality_X <- cbind(1, x1, x2, x3, x4)

z1 <- admission_date
released_X <- cbind(1, z1)



# 2) Define Log Likelihood, Log Prior, and Log Posterior

log_likelihood <- function(beta, mortality_X, released_X, released, died, ongoing) {
  mortality_intercept <- beta[1]
  K <- ncol(mortality_X)

  
  released_intercept <- beta[K + 1]
  
  mortality_logits <- mortality_intercept
  for (i in 2:K) {
    mortality_logits <- mortality_logits + (beta[i] * mortality_X[, i])
  }
  
  released_logits <- released_intercept
  L <- ncol(released_X)
  for (i in 2:L) {
    released_logits <- released_logits + (beta[K + i] * released_X[, i])
  }
  
  log_died <- plogis(mortality_logits, log.p = TRUE)
  log_not_died <- plogis(mortality_logits, lower.tail = FALSE, log.p = TRUE)
  
  log_released <- plogis(released_logits, log.p = TRUE)
  log_not_released <- plogis(released_logits, lower.tail = FALSE, log.p = TRUE)
  
  likelihood <- sum((died * log_died) + (released * (log_not_died + log_released)) + (ongoing * (log_not_died + log_not_released)))
  
  return(likelihood)
}

log_prior <- function(beta, prior_sd = 2.5) {
  return(sum(dnorm(beta, mean = 0, sd = prior_sd, log = TRUE)))
}

log_posterior <- function(beta, mortality_X, released_X, released, died, ongoing) {
  return(log_likelihood(beta, mortality_X, released_X, released, died, ongoing) + log_prior(beta))
}

# 3) Accept Reject Helpers

sample <- function(beta, proposal_sd) {
  m <- length(beta)
  proposal <- beta + rnorm(m, mean = 0, sd = proposal_sd)
  return(proposal)
}

# Method 1: Difference in Log probabilities.
acceptance_probability_log_prob_diff <- function(current_value, proposed_value, mortality_X, released_X, released, died, ongoing) {
  proposal_log_post <- log_posterior(proposed_value, mortality_X, released_X, released, died, ongoing)
  current_log_post <- log_posterior(current_value, mortality_X, released_X, released, died, ongoing)
  log_alpha <- proposal_log_post - current_log_post
  return(log_alpha)
}

# Method 2: Metropolis Hastings
acceptance_probability_metropolis_hastings <- function(current_value, proposed_value, mortality_X, released_X, released, died, ongoing, proposal_sd) {
  
  # alpha = (pi(y | proposal) pi(proposal) q(current | proposal)) / (pi(y | current) pi(current) q(proposal | current))
  # log(alpha) = log((pi(y | proposal) pi(proposal) q(current | proposal)) / (pi(y | current) pi(current) q(proposal | current)))
  # log(alpha) = log(pi(y | proposal)) + log(prior) + log(q(current | proposal)) - (log((pi(y | current)) + log(prior)) - log(q(proposal | current))
  
  proposal_log_post <- log_posterior(proposed_value, mortality_X, released_X, released, died, ongoing)
  current_log_post  <- log_posterior(current_value, mortality_X, released_X, released, died, ongoing)
  
  log_q_current_given_proposal <- sum(dnorm(current_value, mean = proposed_value, sd = proposal_sd, log = TRUE))
  log_q_proposal_given_current <- sum(dnorm(proposed_value, mean = current_value, sd = proposal_sd, log = TRUE))
  
  log_alpha <- (proposal_log_post - current_log_post) + (log_q_current_given_proposal - log_q_proposal_given_current)
  return(log_alpha)
}

# Method 3: Adaptive Metropolis Hastings
adaptive_proposal <- function(current_value, lambda, Sigma) {
  proposal <- mvrnorm(n = 1, mu = current_value, Sigma = lambda * Sigma)
  return(as.vector(proposal))
}

adaptive_metropolis_hastings <- function(mortality_X, released_X, released, died, ongoing, n_iter) {
  m <- ncol(mortality_X) + ncol(released_X)
  current_value <- rep(0, m)

  initial_val <- current_value
  lambda <- 4 / m
  eta <- current_value
  Sigma <- diag(m)
  samples <- matrix(NA, nrow = n_iter, ncol = m)
  samples[1, ] <- current_value

  for (i in 2:n_iter) {
    rate <- (i + 1)^(-0.6)
    proposal <- adaptive_proposal(current_value, lambda, Sigma)
    alpha <- acceptance_probability_log_prob_diff(current_value, proposal, mortality_X, released_X, released, died, ongoing)
    new_value <- if (log(runif(1)) < min(0, alpha)) proposal else current_value
    accepted <- log(runif(1)) < min(0, alpha)
    log_lambda <- log(lambda) + rate * (as.numeric(accepted) - 0.2)
    lambda <- exp(log_lambda)
    difference <- new_value - eta
    eta <- eta + (rate * difference)
    Sigma <- Sigma + rate * (tcrossprod(difference) - Sigma)
    Sigma <- (Sigma + t(Sigma)) / 2
    current_value <- new_value
    samples[i, ] <- current_value
  }
  return(samples)
}



acceptance_probability <- function(type, current_value, proposed_value, mortality_X, released_X, released, died, ongoing, proposal_sd) {
  acc_prob <- 0
  if (type == "log_probability_diff") {
    acc_prob <- acceptance_probability_log_prob_diff(current_value, proposed_value, mortality_X, released_X, released, died, ongoing)
  } else if (type == "metropolis_hastings") {
    acc_prob <- acceptance_probability_metropolis_hastings(current_value, proposed_value, mortality_X, released_X, released, died, ongoing, proposal_sd)
  }
  return(acc_prob)
}

# 4) MCMC Estimation

run_mcmc <- function(mortality_X, released_X, released, died, ongoing, n_iter, proposal_sd) {
  m <- ncol(mortality_X) + ncol(released_X)
  current_beta <- rep(0, m)
  samples <- list(current_beta)
  
  for (i in 2:n_iter) {
    proposed_beta <- sample(current_beta, proposal_sd)
    alpha <- acceptance_probability("metropolis_hastings", current_beta, proposed_beta, mortality_X, released_X, released, died, ongoing, proposal_sd)
    current_beta <- if (log(runif(1)) < alpha) proposed_beta else current_beta
    samples[[i]] <- current_beta
  }
  return(samples)
}



run_mcmc_interface <- function(mortality_X, released_X, released, died, ongoing, n_iter, proposal_sd, burnin=15000, thinning=1, adaptive=FALSE) {
  samples <- NA
  if(adaptive) {
    samples <- adaptive_metropolis_hastings(mortality_X, released_X, released, died, ongoing, n_iter)
    return(samples)
  } else {
    samples <- run_mcmc(mortality_X, released_X, released, died, ongoing, n_iter, 0.2)
  }
  print(nrow(samples))
  burned_samples <- samples[burnin:length(samples)]
  thinned_samples <- (burned_samples[seq(from = 0, to = length(burned_samples), by = thinning)])
  finalized_samples <- do.call(
    rbind,
    thinned_samples
  )
  return(finalized_samples)
}



samples <- run_mcmc_interface(mortality_X, released_X, released, died, ongoing, 15000, 0.2, burnin=25000, thinning=1, adaptive = TRUE)

# Initial results show some poor mixing for some factors.
# diseases and age do alright (acf go down) (indexes 2 and 4)
# for configuration 15000 burn in, 25000 samples, thinning = 1
# 90% accuracy released, 91% accuracy survived.
#
# diseases, age, and hospital (indexes 2 and 4 and 5)
# do alright (acf go down, good caterpillar) for thinning of 2.
# 90% accuracy released, 91% accuracy survived.
#
# Increasing samples and burnin also works.
# acf goes down in all.
# n_iter 55000, burn in 35000 has good acf decline for all.
# Still 90% accuracy released, 91% accuracy survived.
#
acf(samples[, 5])
plot(samples[, 2])





# Mean posterior

mean_posterior <- colMeans(samples)


# Posterior Estimates

beta <- mean_posterior[1]

beta_age_mean <- mean_posterior[2]

beta_gender_mean <- mean_posterior[3]

beta_disease_mean <- mean_posterior[4]

beta_hospitals_mean <- mean_posterior[5]

alpha <- mean_posterior[6]

alpha_date <- mean_posterior[7]

# Probability of death

logits <- beta + (beta_age_mean *  ages) + (beta_gender_mean * genders) + (beta_disease_mean * diseases) + (beta_hospitals_mean * hospitals)

p_died <- plogis(logits)

# Probability of released

logits <- alpha + (alpha_date * admission_date)

p_released <- plogis(logits)

p_deceased <- p_died

p_recovered <- (1 - p_died) * p_released

p_ongoing <- (1 - p_died) * (1 - p_released)


pred_died <- ifelse(p_deceased >= 0.2, 1, 0)
accuracy_died <- mean(pred_died == died)

pred_released <- ifelse(p_released[map_alive] >= 0.5, 1, 0)
accuracy_released <- mean(pred_released == released[map_alive])



