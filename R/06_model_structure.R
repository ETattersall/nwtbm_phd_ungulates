######################################
## 06_random_effect_structure.R
## Testing different structures for the random effects of site and study area on wildlife detections
## Using moose in the snow-free period as a test case
## Started on Nov 19 2026
## Created by Erin Tattersall
######################################



## Load packages
list.of.packages <- c("tidyverse", "ggplot2", "lattice", "magrittr", "posterior", "bayesplot", "rstan", "brms", "patchwork", "tidybayes", "readr")
lapply(list.of.packages, require, character.only = TRUE)



### Load data
all_data <- read.csv("data/nwtbm_camera_stations_seasonal_model_data.csv")

glimpse(all_data)
all_data$X <- NULL

## landcover data
landcover <- read.csv("data/cov_data/nwtbm_sensor_covariate_data.csv")
glimpse(landcover) ## only keep lcc fields (not urban, water, barren, or wetland)
landcover <- landcover |> select(-X, -latitude, -longitude, -sensor_type, -tri_500m, -FireAge, -proportion_burned_500m, -urban, -water, -barren, -wetland)

## add to all_data
all_data <- all_data |> left_join(
  landcover,
  by = c("study_area", "location", "site")
)

glimpse(all_data)

## Convert characters to factors (including the burn binary!) and scale the predictors (including the offset)
all_data <- all_data |> 
  mutate(
    study_area = factor(study_area),
    location   = factor(location),
    site       = factor(site),
    season     = factor(season),
    burned     = factor(burned),
    z.active_days = as.numeric(scale(active_days, center = TRUE, scale = TRUE)),
    z.prop_burned = as.numeric(scale(prop_burned, center = TRUE, scale = TRUE)),
    z.burn_age = as.numeric(scale(burn_age, center = TRUE, scale = TRUE)),
    z.mean_severity = as.numeric(scale(mean_severity, center = TRUE, scale = TRUE)),
    z.conifer = as.numeric(scale(conifer, center = TRUE, scale = TRUE)),
    z.deciduous = as.numeric(scale(deciduous, center = TRUE, scale = TRUE)),
    z.mixed = as.numeric(scale(mixed, center = TRUE, scale = TRUE)),
    z.shrubland = as.numeric(scale(shrubland, center = TRUE, scale = TRUE)),
    z.grassland = as.numeric(scale(grassland, center = TRUE, scale = TRUE))
  )

summary(all_data) #fire year, burn_age, mean and max severity have NAs, centered and scaled

hist(all_data$burned)


## Divide into seasonal datasets
snow_data <- all_data |> filter(season == "snow")
sf_data <- all_data |> filter(season == "snow-free")

hist(snow_data$Moose)
hist(sf_data$Moose) ## both very zero-inflated

glimpse(sf_data)
summary(sf_data)


##### Comparing distributions for the response variable #####

## Testing response distributions with a null model and default priors
m0_gaus <- brm(Moose ~ 1,
               data = sf_data,
               seed = 1234)

m0_pois <- brm(Moose ~ 1,
               data = sf_data,
               family = poisson(),
               seed = 1234)

m0_nb <- brm(Moose ~ 1,
             data = sf_data,
             family = negbinomial(),
             seed = 1234)

m0_zpois <- brm(Moose ~ 1,
                data = sf_data,
                family = zero_inflated_poisson(),
                seed = 1234)

m0_znb <- brm(Moose ~ 1,
                data = sf_data,
                family = zero_inflated_negbinomial(),
                seed = 1234)

## Calculating leave one out scores to compare
loo_gaus <- loo(m0_gaus)
loo_pois <- loo(m0_pois)
loo_nb <- loo(m0_nb)
loo_zpois <- loo(m0_zpois)
loo_znb <- loo(m0_znb)

loo_compare(loo_pois, loo_gaus, loo_nb, loo_zpois, loo_znb)

##          elpd_diff se_diff
# m0_nb       0.0       0.0 
# m0_znb     -0.6       0.7 
# m0_zpois  -28.9      16.3 
# m0_pois  -162.8      41.7 
# m0_gaus  -550.0      83.2

### Compare posterior predictions of nb and znb ()
## Posterior predictive check to compare observed outcome (y) with model-predicted outcome (y-rep)
pp_check(m0_nb, type = "dens_overlay")
pp_check(m0_znb, type = "dens_overlay") ## Zero-inflated model still overpredicts zeroes, but less!!

## Compare residuals with observed outcomes
pp_check(m0_nb, type = "error_scatter_avg")
pp_check(m0_znb, type = "error_scatter_avg")

bayes_R2(m0_znb)
## Linear relationship, though all residuals are above 0 for both. In both cases, the model is consistently under-estimating observed detection values

prior_summary(m0_pois)
prior_summary(m0_nb)
prior_summary(m0_znb)

### Adding variables to a zero-inflated model

# 1. Univariate model - effect of burns on moose detections, with an intercept only zero-inflated model
m1_z0 <- brm(bf(Moose ~ burned, # formula for count process
                zi ~ 1), # formula for zero-inflation process
             data = sf_data,
             family = zero_inflated_negbinomial(),
             seed = 1234,
             iter = 4000,
             warmup = 2000
)
## returned low Tail_ESS with 2000 iterations, ran smoothly with 4000
summary(m1_z0)
pp_check(m1_z0, type = "error_scatter_avg") ## adding an intercept-only zi model slightly increased residual scatter

## add a random intercept of study_area to the zero-inflated model - expecting study_area to influence moose presence at baseline
m1_z_sa<- brm(bf(Moose ~ burned, # formula for count process
                zi ~ (1|study_area)), # formula for zero-inflation process
             data = sf_data,
             family = zero_inflated_negbinomial(),
             seed = 1234,
             iter = 4000,
             warmup = 2000
)
# ran smoothly, no warnings
mcmc_plot(m1_z_sa, type = "trace") # no divergences
summary(m1_z_sa) #random intercept in zi model seems to account for lots of variation...
pp_check(m1_z_sa, type = "error_scatter_avg")
pp_check(m1_z_sa, type = "dens_overlay") ## still over-predicting number of zeros, under-predicting observations




## add study_area random intercept to count model
m1_sa_z_sa<- brm(bf(Moose ~ burned + (1|study_area), # formula for count process
                 zi ~ (1|study_area)), # formula for zero-inflation process
              data = sf_data,
              family = zero_inflated_negbinomial(),
              seed = 1234,
              iter = 4000,
              warmup = 2000,
              control = list(adapt_delta = 0.96)
) ## adding study_area to count model resulted in 7 divergent transitions, resolved by increasing delta to 0.96
mcmc_plot(m1_sa_z_sa, type = "trace")

summary(m1_sa_z_sa)
pp_check(m1_sa_z_sa, type = "error_scatter_avg")
pp_check(m1_sa_z_sa, type = "dens_overlay")


## add the offset to both sides of the model
m2 <- brm(bf(Moose ~ burned + (1|study_area) + offset(z.active_days), # formula for count process
             zi ~ (1|study_area) + offset(z.active_days)), # formula for zero-inflation process
          data = sf_data,
          family = zero_inflated_negbinomial(),
          seed = 1234,
          iter = 4000,
          warmup = 2000,
          control = list(adapt_delta = 0.96)
) ## ran smoothly, no warnings

mcmc_plot(m2, type = "trace") # no divergences
# Plot posterior distributions of parameters
mcmc_plot(m2, type = "hist", bins = 30)
## compare to posterior from above models
mcmc_plot(m1_sa_z_sa, type = "hist", bins = 30) ## similar means, but more uniform shape when offset is added

summary(m2) # better (narrower) estimation of burned compared to null model with no random effects (in either model)
pp_check(m2, type = "error_scatter_avg")
pp_check(m2, type = "dens_overlay") ## adding offset of active days results in even more over-prediction of zeroes and ones. Still under-represents higher detections too


## add site random intercept to zi model
m3 <- brm(bf(Moose ~ burned + (1|study_area) + offset(z.active_days), # formula for count process
             zi ~ (1|study_area/site) + offset(z.active_days)), # formula for zero-inflation process
          data = sf_data,
          family = zero_inflated_negbinomial(),
          seed = 1234,
          iter = 4000,
          warmup = 2000,
          control = list(adapt_delta = 0.96)
) ## ran smoothly, no warnings

mcmc_plot(m3, type = "hist", bins = 30) # increases variance on main effect (expected).

summary(m3) ## site seems to account for more variation in presence/absence than study_area

pp_check(m3, type = "error_scatter_avg") # slightly better prediction of mean detections (1-4)

## add site random intercept to count model
m4 <- brm(bf(Moose ~ burned + (1|study_area/site) + offset(z.active_days), # formula for count process
             zi ~ (1|study_area/site) + offset(z.active_days)), # formula for zero-inflation process
          data = sf_data,
          family = zero_inflated_negbinomial(),
          seed = 1234,
          iter = 4000,
          warmup = 2000,
          control = list(adapt_delta = 0.96)
) ## ran smoothly, no warnings

pp_check(m4, type = "error_scatter_avg") ## fewer extreme differences! getting closer...



## add study_area and site random slope to count model (keep zi as random intercept, since there is no slope)
m5 <- brm(bf(Moose ~ burned + (burned|study_area/site) + offset(z.active_days), # formula for count process
             zi ~ (1|study_area/site) + offset(z.active_days)), # formula for zero-inflation process
          data = sf_data,
          family = zero_inflated_negbinomial(),
          seed = 1234,
          iter = 4000,
          warmup = 2000,
          control = list(adapt_delta = 0.96)
)

mcmc_plot(m5, type = "hist", bins = 30)
pp_check(m5, type = "error_scatter_avg") # slightly closer...
summary(m5)

prior_summary(m5)


## Check influence of priors by drawing from the prior distribution. Set weakly informative prior for slope parameter, use defaults for others
m5_priors <- c(
  prior(normal(0, 10), class = "b") # slope on burned - expected to be centered on 0 with large sd 
)

m5_prior_only <- brm(bf(Moose ~ burned + (burned|study_area/site) + offset(z.active_days), # formula for count process
                        zi ~ (1|study_area/site) + offset(z.active_days)), # formula for zero-inflation process
                     data = sf_data,
                     family = zero_inflated_negbinomial(),
                     seed = 1234,
                     iter = 4000,
                     warmup = 2000,
                     control = list(adapt_delta = 0.96),
                     prior = m5_priors,
                     sample_prior = "only"
)

## confirm prior summary
prior_summary(m5_prior_only)

## Check prior distribution
mcmc_plot(m5_prior_only, type = "hist", bins = 30)

# New data for prediction
new_burned   <- data.frame(burned = c("0", "1"), 
                           z.active_days = seq(-3,3, length.out = 702), 
                           study_area = sf_data$study_area,
                           site = sf_data$site)

# Predict y across new burned data observed
prior_y  <- posterior_predict(m5_prior_only, newdata = new_burned, draws = 200)

# What does the prior imply for moose?
range(prior_y)

quantile(prior_y, c(0.05, 0.50, 0.95))

# Does a weakly informative prior influence model prediction?
m5a <- brm(bf(Moose ~ burned + (burned|study_area/site) + offset(z.active_days), # formula for count process
              zi ~ (1|study_area/site) + offset(z.active_days)), # formula for zero-inflation process
           data = sf_data,
           family = zero_inflated_negbinomial(),
           seed = 1234,
           iter = 4000,
           warmup = 2000,
           control = list(adapt_delta = 0.97),
           prior = m5_priors
) #1 Divergent transition disappeared when delta increased to 0.97

mcmc_plot(m5a, type = "hist", bins = 30)
pp_check(m5a, type = "error_scatter_avg") 
summary(m5a)


## posterior hypothesis testing - what is the posterior probability that the parameter for burned is > 0?
m5a_post_samples <- as.data.frame(m5a)

glimpse(m5a_post_samples) ## b_burned1

## proportion of samples > 0
length(which(m5a_post_samples$b_burned1 > 0))/ length(m5a_post_samples$b_burned1) * 100
## 93%

## LOO model comparison
loo_m1_z0 <- loo(m1_z0)
loo_m1_z_sa <- loo(m1_z_sa)
loo_m1_sa_z_sa <- loo(m1_sa_z_sa, moment_match = TRUE)
loo_m2 <- loo(m2, moment_match = TRUE)
loo_m3 <- loo(m3, moment_match = TRUE)
loo_m4 <- loo(m4, moment_match = TRUE)
loo_m5 <- loo(m5, moment_match = TRUE)
loo_m5a <- loo(m5a, moment_match = TRUE)


loo_compare(loo_m1_z0, loo_m1_z_sa, loo_m1_sa_z_sa, loo_m2, loo_m3, loo_m4, loo_m5, loo_m5a)
# elpd_diff se_diff
# m4           0.0       0.0  
# m5a         -2.3       1.5  
# m5          -2.5       1.6  
# m3          -8.2       5.1  
# m1_sa_z_sa -21.2       7.5  
# m2         -25.1       7.0  
# m1_z0      -29.8       8.8  
# m1_z_sa    -29.8       8.8

## m4 (nested random intercept in both models) has highest expected log-predictive density, slightly more predictive power than random slope models
## Continue modelling using this random effects structure with a weakly informative prior


## Add weakly informative priors to m4 (use same prior as m5)
m4a <- brm(bf(Moose ~ burned + (1|study_area/site) + offset(z.active_days), # formula for count process
              zi ~ (1|study_area/site) + offset(z.active_days)), # formula for zero-inflation process
           data = sf_data,
           family = zero_inflated_negbinomial(),
           seed = 1234,
           iter = 4000,
           warmup = 2000,
           control = list(adapt_delta = 0.97),
           prior = m5_priors,
           save_pars = save_pars(all = TRUE) #save all parameters
) ## ran smoothly, no divergent transitions!

loo_m4a <- loo(m4a, moment_match = TRUE)

loo_compare(loo_m1_z0, loo_m1_z_sa, loo_m1_sa_z_sa, loo_m2, loo_m3, loo_m4, loo_m4a, loo_m5, loo_m5a)
#             elpd_diff se_diff
# m4a          0.0       0.0  
# m4           0.0       0.5  
# m5a         -2.3       1.5  
# m5          -2.5       1.5  
# m3          -8.2       5.2  
# m1_sa_z_sa -21.2       7.4  
# m2         -25.1       7.0  
# m1_z0      -29.8       8.8  
# m1_z_sa    -29.8       8.8 


#### Compare the burned estimates from all models to see if the random effect structure influences the burned estimate

# Extract summary statistics for burned coefficient
coef_df <- bind_rows(
  posterior_summary(m1_z0, variable = "b_burned1") |>
    as.data.frame() |>
    mutate(model = "No RE, ZI NULL, no offset"),
  
  posterior_summary(m1_z_sa, variable =  "b_burned1") |>
    as.data.frame() |>
    mutate(model = "No RE, ZE RI study area, no offset"),
  
  posterior_summary(m1_sa_z_sa, variable =  "b_burned1") |>
    as.data.frame() |>
    mutate(model = "RI SA, ZI RI, no offset"),
  
  posterior_summary(m2, variable =  "b_burned1") |>
    as.data.frame() |>
    mutate(model = "RI SA, ZI RI"),
  
  posterior_summary(m3, variable =  "b_burned1") |>
    as.data.frame() |>
    mutate(model = "RI SA, ZI RI SA/site"), 
  
  posterior_summary(m4, variable =  "b_burned1") |>
    as.data.frame() |>
    mutate(model = "RI SA/site, ZI RI SA/site"),
  
  posterior_summary(m5, variable =  "b_burned1") |>
    as.data.frame() |>
    mutate(model = "RS SA/site, ZI RI SA/site"),
  
  posterior_summary(m5a, variable =  "b_burned1") |>
    as.data.frame() |>
    mutate(model = "RS SA/site, ZI RI SA/site, weak priors"),
) |>
  rename(
    estimate = Estimate,
    lower = Q2.5,
    upper = Q97.5
  )

coef_df


## Plot the estimates for the burn predictor
re_coefs <- ggplot(coef_df,
                   aes(x = estimate,
                       y = factor(model, levels = rev(model)))) +
  geom_point(size = 3) +
  geom_errorbar(aes(xmin = lower, xmax = upper),
                width = 0.15,
                linewidth = 0.8) +
  geom_vline(xintercept = 0,
             linetype = "dashed",
             colour = "red") +
  labs(
    x = "Burn effect estimate (posterior mean)",
    y = NULL,
    title = "Effect of burn treatment across alternative random-effect structures"
  ) +
  theme_bw() +
  theme(
    panel.grid.minor = element_blank()
  ) +
  theme(axis.text = element_text(size = 14)) +
  theme(axis.title = element_text(size = 16)) +
  theme(title = element_text(size = 20))

win.graph()
re_coefs

## Save 
ggsave("figures/data_exploration/model_random_effects_structure.png", re_coefs, width = 18, height = 12, dpi = 300)


## LOO model comparison
loo_m1_z0 <- loo(m1_z0)
loo_m1_z_sa <- loo(m1_z_sa)
loo_m1_sa_z_sa <- loo(m1_sa_z_sa, moment_match = TRUE)
loo_m2 <- loo(m2, moment_match = TRUE)
loo_m3 <- loo(m3, moment_match = TRUE)
loo_m4 <- loo(m4, moment_match = TRUE)
loo_m5 <- loo(m5, moment_match = TRUE)
loo_m5a <- loo(m5a, moment_match = TRUE)


loo_compare(loo_m1_z0, loo_m1_z_sa, loo_m1_sa_z_sa, loo_m2, loo_m3, loo_m4, loo_m5, loo_m5a)
# elpd_diff se_diff
# m4           0.0       0.0  
# m5a         -2.3       1.5  
# m5          -2.5       1.6  
# m3          -8.2       5.1  
# m1_sa_z_sa -21.2       7.5  
# m2         -25.1       7.0  
# m1_z0      -29.8       8.8  
# m1_z_sa    -29.8       8.8


## m4 (nested random intercept in both models) has highest expected log-predictive density, slightly more predictive power than random slope models
## However, since I don't really have mechanistic hypothesis for a random slope for each study area, I shouldn't include this
## Continue modelling using this random effects structure with a weakly informative prior

## Is coding random intercepts as (1|study_area/site) equivalent to (1|study_area) + (1|site)?
## it shouldn't be. (1|study_area/site) indicates that the intercept varies among study_areas and sites within study_areas
## (1|study_area) + (1|site) indicates that the intercept varies among study_area and sites (does not calculate correlation between study_area and site, I think)
m4b <- brm(bf(Moose ~ burned + (1|study_area) + (1|site) + offset(z.active_days), # formula for count process
              zi ~ (1|study_area) + (1|site) + offset(z.active_days)), # formula for zero-inflation process
           data = sf_data,
           family = zero_inflated_negbinomial(),
           seed = 1234,
           iter = 4000,
           warmup = 2000,
           control = list(adapt_delta = 0.97),
           prior = m5_priors,
           save_pars = save_pars(all = TRUE) #save all parameters
)
summary(m4b)
summary(m4a)

## generally seem comparable in both run time and estimates

### Testing adding a habitat variable to the ZI model
glimpse(sf_data)
 
## For moose, add mixed to ZI model

m4c <- brm(bf(Moose ~ burned + (1|study_area) + (1|site) + offset(z.active_days), # formula for count process
              zi ~ z.mixed + (1|study_area) + (1|site) + offset(z.active_days)), # formula for zero-inflation process
           data = sf_data,
           family = zero_inflated_negbinomial(),
           seed = 1234,
           iter = 4000,
           warmup = 2000,
           control = list(adapt_delta = 0.97),
           prior = m5_priors,
           save_pars = save_pars(all = TRUE) #save all parameters
)
 
summary(m4c) #z.mixed seems to have strong effect on presence

mcmc_plot(m4c, type = "trace") ## good mixing

## loo comparison of model predictive accuracy
loo_m4c <- loo(m4c, moment_match = TRUE) ## Errors in calculating valid predictions

pp_check(m4c, type = "error_scatter_avg")
pp_check(m4a, type = "error_scatter_avg")

bayes_R2(m4a) #0.317
bayes_R2(m4c) #0.308 

## Comparing variance explained to simpler RI structure
bayes_R2(m1_z_sa) # No RE, ZI RI study_area, no offset - 0.016
bayes_R2(m2) # RI of SA in both parts - 0.22
bayes_R2(m3) # RI of SA in count model, site/SA in ZI - 0.28
bayes_R2(m4) # RI of site/SA in both parts - 0.32
bayes_R2(m5)

## Plot coefficients of m4a and m4c together
m4_coefs <- bind_rows(
  posterior_summary(m4a, variable =  "b_burned1") |>
  as.data.frame() |>
  mutate(model = "ZI NULL"),

posterior_summary(m4c, variable =  "b_burned1") |>
  as.data.frame() |>
  mutate(model = "ZI z.mixedforest"),
) |>
  rename(
    estimate = Estimate,
    lower = Q2.5,
    upper = Q97.5
  )

m4_coefs_plot <- ggplot(m4_coefs,
                   aes(x = estimate,
                       y = factor(model, levels = rev(model)))) +
  geom_point(size = 3) +
  geom_errorbar(aes(xmin = lower, xmax = upper),
                width = 0.15,
                linewidth = 0.8) +
  geom_vline(xintercept = 0,
             linetype = "dashed",
             colour = "red") +
  labs(
    x = "Burn effect estimate (posterior mean)",
    y = NULL,
    title = "Burn estimates with and without ZI habitat variable"
  ) +
  theme_bw() +
  theme(
    panel.grid.minor = element_blank()
  ) +
  theme(axis.text = element_text(size = 14)) +
  theme(axis.title = element_text(size = 16)) +
  theme(title = element_text(size = 20))

win.graph()
m4_coefs_plot
## Save 
ggsave("figures/data_exploration/burn_est_compare_zi_habitat.png", m4_coefs_plot, width = 18, height = 12, dpi = 300)

## Including a habitat variable in the ZI model seems to have a strong effect on moose presence, and slightly reduces the estimate of the burned variable
## However, it doesn't affect the model fit, as hoped  (basically same variance explained)



#### Testing different prior on shape distribution ####
#### Consider adjusting the prior for the shape parameter, which might adjust the expected spread of the negative binomial? 
## I think it should more closely approximate poisson (fewer zeroes, mean slightly more right-skewed), so increase the mean of the shape parameter?

## adjust the inverse gamma prior to define the shape of the negative binomial
m5_priors2 <- c(
  prior(normal(0, 10),         class = "b"),       # slope on burned - expected to be centered on 0 with large sd (more df allow for heavier tails)
  prior(inv_gamma(0.8, 0.3),         class = "shape") ## inv_gamma parameterized by alpha (shape) and beta (scale) - try doubling shape
  )


m5_prior_only2 <- brm(bf(Moose ~ burned + (burned|study_area/site) + offset(z.active_days), # formula for count process
                         zi ~ (1|study_area/site) + offset(z.active_days)), # formula for zero-inflation process
                      data = sf_data,
                      family = zero_inflated_negbinomial(),
                      seed = 1234,
                      iter = 4000,
                      warmup = 2000,
                      control = list(adapt_delta = 0.96),
                      prior = m5_priors2,
                      sample_prior = "only"
)

## confirm prior summary
prior_summary(m5_prior_only2)

## Check prior distribution
mcmc_plot(m5_prior_only2, type = "hist", bins = 30)


## Test in model
m5b <- brm(bf(Moose ~ burned + (burned|study_area/site) + offset(z.active_days), # formula for count process
          zi ~ (1|study_area/site) + offset(z.active_days)), # formula for zero-inflation process
       data = sf_data,
       family = zero_inflated_negbinomial(),
       seed = 1234,
       iter = 4000,
       warmup = 2000,
       control = list(adapt_delta = 0.96),
       prior = m5_priors2
) #1 divergent transition after warm-up

mcmc_plot(m5b, type = "trace")
mcmc_plot(m5b, type = "hist", bins = 30, variable = "shape") # shape parameter distribution more right-skewed

summary(m5b)

prior_summary(m5b)

pp_check(m5b, type = "error_scatter_avg")
pp_check(m5b, type = "dens_overlay")

### Doesn't seem like adjusting the shape of the inverse gamma affects model prediction too much...



