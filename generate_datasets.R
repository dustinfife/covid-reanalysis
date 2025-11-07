require(bluepill)
set.seed(1212)
# regular data ------------------------------------------------------------

fixed = c(0, .2, .5, .3, .2)
random = c(.1, .5, 0, .02, 0.4)
vars = list(
  y = c(0, 1, 2),
  x1 = c(0, 1, 2),
  a = c("no", "yes"),
  b = c("no", "mild", "moderate", "severe"),
  x2 = c(0, 1, 2),
  ID = paste0("ID", round(runif(200, 10000, 99999)), sample(letters, 200, replace=T))
)
d = mixed_model(fixed, random, sigma = .3, clusters=200, n_per = c(7, 2), vars=vars,
                interaction = list(from=c(1), to=c(2), coef=c(.2)),
                polynomials = list(var = c(4), degree = c(2), coef = c(.2)))
write.csv(d, "data/normal.csv", row.names=F)

# nonlinear data ----------------------------------------------------------

fixed = c(0, .2, .5, .3, .2)
random = c(.1, .5, 0, .2, .1)
vars = list(
  y = c(10, 3, 1),
  x1 = c(22, 7, 1),
  a = c("no", "yes"),
  b = c("no", "mild", "moderate", "severe"),
  x2 = c(55, 15, 1),
  ID = paste0("ID", round(runif(200, 10000, 99999)), sample(letters, 200, replace=T))
)
d = mixed_model(fixed, random, sigma = .3, clusters=200, n_per = c(5, 1), vars=vars, 
                polynomials  = list(c(1,4), c(2,2), c(.3,0)))
write.csv(d, "data/nonlinear.csv", row.names=F)


# simpson's paradox -------------------------------------------------------
library(lme4)
library(dplyr)
library(ggplot2)

# --- Simulation parameters ---
J = 25                                   # number of clusters
n_min = 20; n_max = 60                   # per-cluster sizes
beta_within = -1.0                       # within-cluster slope (negative)
gamma_between = 2.0                      # how strongly cluster intercept rises with mean(x)
sd_x_within = 0.8                        # within-cluster spread of x
sd_alpha_noise = 0.5                     # extra intercept noise
sd_eps = 1.0                             # observation noise

# --- Build clusters with negative within slope but positive between trend ---
sim_list = vector("list", J)
for (j in 1:J) {
  n_j = sample(n_min:n_max, 1)
  mu_xj = rnorm(1, mean = 0, sd = 2)                      # cluster mean x
  alpha_j = 1 + gamma_between*mu_xj + rnorm(1, 0, sd_alpha_noise)  # intercept tied to mu_xj
  
  x = rnorm(n_j, mean = mu_xj, sd = sd_x_within)
  # negative within slope acts on (x - mu_xj) so "within" is cleanly negative
  y_mean = alpha_j + beta_within*(x - mu_xj)
  y = y_mean + rnorm(n_j, 0, sd_eps)
  
  sim_list[[j]] = data.frame(cluster = paste0("c", j), x = x, y = y, mu_x = mu_xj)
}
d = bind_rows(sim_list) %>%
  group_by(cluster) %>%
  mutate(x_c = x - mean(x)) %>%
  ungroup()

write.csv(d, "data/simpsons.csv", row.names=F)




