##########################################
## 07_moose_models.R
## Modelling moose detections as a function of wildfire variables in snow and snow-free seasons
## Started on Dec 1, 2026 by Erin Tattersall
## Data: NWTBM camera data
#########################################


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

# --------------------------------
# Create summary and model functions
# --------------------------------

## Run model
run_moose_model <- function(formula, df, adapt_delta){ # arguments same as formula, data, and adapt_delta in brm
  brm(formula = formula,
      data = df,
      family = zero_inflated_negbinomial(),
      prior = prior_burned,
      iter = 4000,
      warmup = 2000,
      control = list(adapt_delta = adapt_delta),
      seed = 1234
  )
}

### Save diagnostics in new figures and output folders
# Create output directories if not already done
# dir.create("figures/Moose_models", recursive = TRUE, showWarnings = FALSE)
# dir.create("output/model_summaries/Moose_models", recursive = TRUE, showWarnings = FALSE)

## Generate model diagnostic plots
save_diagnostic_plots <- function(model_list, model_type) { # arguments correspond to the list of models (Snow-Free, Snow) and the name of the model type (e.g. "burned")
  
  for (mod_name in names(model_list)) {
    
    mod <- model_list[[mod_name]]
    
    ## MCMC diagnostics
    p1 <- mcmc_plot(mod, type = "trace")
    p2 <- mcmc_plot(mod, type = "hist")
    p3 <- mcmc_plot(mod, type = "rhat")
    p4 <- mcmc_plot(mod, type = "neff")
    
    mcmc_panel <- (p1 / p2) | (p3 / p4)
    
    mcmc_file <- paste0(
      "figures/Moose_models/", model_type,
      "_", mod_name,
      "_mcmc.png"
    )
    
    ggsave(
      filename = mcmc_file,
      plot = mcmc_panel,
      width = 12,
      height = 10,
      dpi = 300
    )
    
    message("Saved: ", normalizePath(mcmc_file))
    
    ## Posterior predictive checks
    p5 <- pp_check(mod, type = "dens_overlay") +
      theme_classic(base_size = 14)
    
    p6 <- pp_check(mod, type = "error_scatter_avg") +
      theme_classic(base_size = 14)
    
    pp_panel <- p5 | p6
    
    pp_file <- paste0(
      "figures/Moose_models/",
      model_type,
      "_", mod_name, 
      "_ppcheck.png"
    )
    
    ggsave(
      filename = pp_file,
      plot = pp_panel,
      width = 12,
      height = 10,
      dpi = 300
    )
    
    message("Saved: ", normalizePath(pp_file))
  }
}

## Save a summary of model diagnostics

save_diagnostic_summary <- function(model_list, model_type){

diag_summary <- map_dfr(
  
  names(model_list),
  
  function(mod_name) {
    
    mod <- model_list[[mod_name]]
    
    r2 <- bayes_R2(mod) ## calculate variance explained as Bayes R-squared
    
    draws <- posterior::summarise_draws(mod)
    
    tibble(
      Model = mod_name,
      Bayes_R2 = mean(r2[,1]),
      R2_lower = quantile(r2[,1], 0.025),
      R2_upper = quantile(r2[,1], 0.975),
      Max_Rhat = max(draws$rhat, na.rm = TRUE), ## summarize Max Rhat (chain-mixing) from draws
      Min_ESS = min(draws$ess_bulk, na.rm = TRUE) ## summarize minimum effective sample size
    )
    
  }
  
)

diag_summary

## Save diagnostic table
write.csv(diag_summary, paste0(
          "output/model_summaries/Moose_models/",
          model_type, "_", "model_diagnostic_summary.csv"),
          row.names = FALSE)
}

## Generate and save a summary of parameter estimates based on posterior draws
save_posterior_summary <- function(parameters, model_list, model_type){ ## parameters = list of parameters to extract

# list parameters for which to extract posteriors
base_labels <- parameters

## Create dataframe of combined summary estimates for parameters in base_labels
effect_df <- purrr::imap_dfr(
  model_list,
  ~ as_draws_df(.x) |> # extract posterior draws and pivot into long form
    select(any_of(base_labels)) |>
    pivot_longer(
      everything(),
      names_to = "Variable",
      values_to = "Estimate"
    ) |>
    group_by(Variable) |>
    summarise(  ## summarise posterior draws
      median  = median(Estimate),
      lower95 = quantile(Estimate, 0.025),
      upper95 = quantile(Estimate, 0.975),
      lower50 = quantile(Estimate, 0.25),
      upper50 = quantile(Estimate, 0.75),
      .groups = "drop"
    ) |>
    mutate(Season = .y)
)


effect_df

write_csv(
  effect_df, paste0(
  "output/model_summaries/Moose_models/", 
  model_type, "_", "model_parameter_estimates.csv")
)

}



## Generate a summary of fixed effect estimates to be used in generating coefficient plots
# Output is a list containing draws for fixed effects parameters and a summary
make_coef_summary <- function(model_list, coef, term) { #coef is the fixed effect(s) to be extracted as a character string, term is the coef name(s) (as character string) to be used in the summary
  
  stopifnot(length(coef) == length(term))
  
  result <- map2(
    coef,
    term,
    \(coef_i, term_i) {
      
      ## Extract posterior draws
      coef_draws <- map_dfr(
        names(model_list),
        function(mod_name) {
          
          model_list[[mod_name]] |>
            tidybayes::gather_draws(
              b_Intercept,
              !!sym(coef_i)
            ) |>
            mutate(
              season = mod_name,
              estimate = .value
            ) |>
            filter(.variable == coef_i) |>
            select(season, estimate)
        }
      )
      
      ## Summarize draws
      coef_summary <- coef_draws |>
        group_by(season) |>
        summarise(
          mean = mean(estimate),
          l95 = quantile(estimate, 0.025),
          u95 = quantile(estimate, 0.975),
          l50 = quantile(estimate, 0.25),
          u50 = quantile(estimate, 0.75),
          .groups = "drop"
        ) |>
        dplyr::mutate(term = term_i)
      
      list(
        coef_draws = mutate(coef_draws, term = term_i),
        coef_summary = coef_summary
      )
    }
  )
  
  list(
    coef_draws = map_dfr(result, "coef_draws"),
    coef_summary = map_dfr(result, "coef_summary")
  )
}


## Calculating the posterior probability that the parameter is < 0 or > 0
save_hyp_test <- function(coef_object, model_type) { #coef object = output of make_coef_summary, with coef_draws and coef_summary
  
  ## join the mean estimate to each posterior draw
  hyp_test <- coef_object$coef_draws |>
    left_join(
      coef_object$coef_summary |>
        select(season, term, mean),
      by = c("season", "term")
    ) |>
    # for each term, calculate the probability of being greater or less than 0, depending on whether the mean is positive or negative
    group_by(season, term, mean) |>
    summarise(
      probability = if (first(mean) >= 0) {
        mean(estimate > 0) * 100
      } else {
        mean(estimate < 0) * 100
      },
      direction = if_else(
        first(mean) >= 0,
        "over 0",
        "under 0"
      ),
      .groups = "drop"
    )
  
  write_csv(
    hyp_test, paste0(
      "output/model_summaries/Moose_models/", 
      model_type, "_", "model_hypothesis_testing.csv")
  )
}


## Create function for coefficient plot
make_coefficient_plot <- function(coef_summary, ...){ # where coef_summary needs fields: season, mean, l95, u95, l50, u50, term, model
  
  pd <- position_dodge(width = 0.8) # assigning a standard dodge width
  
  ggplot(
    coef_summary,
    aes(
      x = mean,
      y = term,
      colour = season
    )
  ) +
    ## facet by model
    facet_grid( 
      model ~ .,
      scales = "free_y",
      space = "fixed"
    ) +
    # Create 95% credible intervals
    geom_linerange(
      aes(
        xmin = l95,
        xmax = u95,
        y = term,
        colour = season
      ),
      position = pd,
      inherit.aes = FALSE,
      linewidth = 0.8
    ) +
    # Create 50% credible interval
    geom_linerange(
      aes(
        xmin = l50,
        xmax = u50,
        y = term,
        colour = season
      ),
      position = pd,
      inherit.aes = FALSE,
      linewidth = 2
    ) +
    geom_point(
      aes(
        x = mean,
        y = term,
        colour = season
      ),
      position = pd,
      inherit.aes = FALSE,
      size = 3
    ) +
    geom_vline(
      xintercept = 0,
      linetype = "dashed"
    ) +
    
    scale_colour_manual(
      values = c(
        "Snow_Free" = "salmon",
        "Snow" = "steelblue"
      )
    ) +
    
    labs(
      x = NULL,
      y = "Posterior estimate (log scale)"
    ) +
    
    theme_classic(base_size = 14) +
    
    theme(
      legend.position = "none",
      axis.title.y = element_text(face = "bold"),
      axis.text = element_text(colour = "black")
    )
}

# --------------------------------
# Model 1: Burn binary 
# --------------------------------

## univariate predictor of burned/unburned (categorical)
## random nested intercept in both count and zero-process


## set weakly informative prior for predictor variables, leave defaults for others
## remember priors are in log space (so exponential is the true effect)
prior_burned <- c(
  prior(normal(0, 10),         class = "b")       # slope on burned - expected to be centered on 0 with moderate variance
)

## Draw from the prior distribution based on the model
bbsf_prior_only <- brm(bf(Moose ~ burned + (1|study_area/site) + offset(z.active_days), # formula for count process
                          zi ~ (1|study_area/site) + offset(z.active_days)), # formula for zero-inflation process
                       data = sf_data,
                       family = zero_inflated_negbinomial(),
                       seed = 1234,
                       iter = 4000,
                       warmup = 2000,
                       control = list(adapt_delta = 0.96),
                       sample_prior = "only"
)

# New data for prediction
new_burned   <- data.frame(burned = c("0", "1"), 
                           z.active_days = seq(-3,3, length.out = 702), 
                           study_area = sf_data$study_area,
                           site = sf_data$site)

# Predict y across new burned data observed
prior_y  <- posterior_predict(bbsf_prior_only, newdata = new_burned, draws = 200)

# What does the prior imply for moose?
range(prior_y)
## [1]    0 70867299963
quantile(prior_y, c(0.05, 0.50, 0.95))
## 5% 50% 95% 
## 0   2  85   


## Check prior distribution
mcmc_plot(bbsf_prior_only, type = "hist", bins = 30)

## check prior summary
prior_summary(bbsf_prior_only) ## prior for correlation matrix is lkj_corr_cholesky(1), which is essentially flat for 2D correlation structure. Left as-is

## acceptably weakly informative - range for moose detections is huge but the mean distribution is in the right place


### Fit snow-free and snow burned models, then combine in a list (this way they can be re-run separately and summarized together)
  
Snow_Free <- run_moose_model(formula = bf(Moose ~ burned + (1|study_area/site) + offset(z.active_days), # formula for count process
                                          zi ~ (1|study_area/site) + offset(z.active_days)), # formula for zero-inflation process
                             df = sf_data,
                             adapt_delta = 0.97
                             )

Snow_burned <- run_moose_model(formula = bf(Moose ~ burned + (1|study_area/site) + offset(z.active_days), # formula for count process
                                     zi ~ (1|study_area/site) + offset(z.active_days)), # formula for zero-inflation process
                        df = snow_data,
                        adapt_delta = 0.99
)# 1 divergent transition with delta = 0.98, disappeared with 0.99

## Combine in list and name models
burned_models <- list(Snow_Free, Snow)

names(burned_models) <- c("Snow_Free", "Snow")

names(burned_models)


### Generate and save model diagnostic and predictive check plots
save_diagnostic_plots(model_list = burned_models,
                       model_type = "burned")


### Save a summary of model diagnostics
save_diagnostic_summary(model_list = burned_models,
                         model_type = "burned")

### Save a summary of estimates based on posterior draws
save_posterior_summary(parameters = c("b_Intercept",
                                      "b_zi_Intercept",
                                      "b_burned1",
                                      "sd_study_area__Intercept",
                                      "sd_study_area:site__Intercept",
                                      "sd_study_area_zi__Intercept",
                                      "sd_study_area:site_zi__Intercept"),
                       model_list = burned_models,
                       model_type = "burned")
  


# Generate coefficient draws and summary
burned_coef <- make_coef_summary(burned_models, 
                                       coef = "b_burned1",
                                       term = "burned")

burned_coef$coef_summary
burned_coef$coef_draws


## What is the probability that the burned coefficient is greater than 0?
coef_over_zero(burned_models, "b_burned1")
#       season    parameter prob_gt_zero
#   1 Snow_Free b_burned1         99.5
#   2 Snow      b_burned1        100

# --------------------------------
# Model 2: proportion burned
# --------------------------------

## Univariate fixed effect of proportion burned, with nested random intercept in count and zero process

## keep same priors, should work for other models
### Fit snow-free and snow burned models, then combine in a list (this way they can be re-run separately and summarized together)


Snow_Free <-  run_moose_model(formula = bf(Moose ~ z.prop_burned + (1|study_area/site) + offset(z.active_days), # formula for count process
                                           zi ~ (1|study_area/site) + offset(z.active_days)), # formula for zero-inflation process
                              df = sf_data,
                              adapt_delta = 0.97
)## ran with no divergences!


Snow <-  run_moose_model(formula = bf(Moose ~ z.prop_burned + (1|study_area/site) + offset(z.active_days), # formula for count process
                                      zi ~ (1|study_area/site) + offset(z.active_days)), # formula for zero-inflation process
                         df = snow_data,
                         adapt_delta = 0.97
)## also ran smoothly :)

## Combine in list and name models
prop_models <- list(Snow_Free, Snow)

names(prop_models) <- c("Snow_Free", "Snow")

names(prop_models)

summary(prop_models[[1]])
summary(prop_models[[2]])

### Generate and save model diagnostic and predictive check plots
save_diagnostic_plots(prop_models, "propburned")

save_diagnostic_summary(prop_models, "propburned")


### Save a summary of estimates based on posterior draws
save_posterior_summary(parameters = c("b_Intercept",
                                      "b_zi_Intercept",
                                      "b_z.prop_burned",
                                      "sd_study_area__Intercept",
                                      "sd_study_area:site__Intercept",
                                      "sd_study_area_zi__Intercept",
                                      "sd_study_area:site_zi__Intercept"),
                       model_list = prop_models,
                       model_type = "propburned")

### Summary of prop model coefficients
prop_coef <- make_coef_summary(prop_models, coef = "b_z.prop_burned", term = "z.prop_burned")

prop_coef$coef_draws

prop_coef$coef_summary




# ------------------------------------
# Model 3: Prop_burned * burn_age
# ------------------------------------
### Fit snow-free and snow models together


Snow_Free <- run_moose_model(formula = bf(Moose ~ z.prop_burned*z.burn_age + (1|study_area/site) + offset(z.active_days), # formula for count process
                                          zi ~ (1|study_area/site) + offset(z.active_days)), # formula for zero-inflation process
                             df = sf_data,
                             adapt_delta = 0.99
                             ) ## no divergences!!


Snow <- run_moose_model(formula = bf(Moose ~ z.prop_burned*z.burn_age + (1|study_area/site) + offset(z.active_days), # formula for count process
                                     zi ~ (1|study_area/site) + offset(z.active_days)), # formula for zero-inflation process
                        df = snow_data,
                        adapt_delta = 0.99
                        ) ## also all clear :D

## Combine in list and name models
prop_age_models <- list(Snow_Free, Snow)

names(prop_age_models) <- c("Snow_Free", "Snow")

summary(prop_age_models[[1]])

### Generate and save model diagnostic and predictive check plots
save_diagnostic_plots(prop_age_models, "propburned_burnage")

save_diagnostic_summary(prop_age_models, "propburned_burnage")

### Save a summary of estimates based on posterior draws
save_posterior_summary(parameters = c("b_Intercept",
                                      "b_zi_Intercept",
                                      "b_z.prop_burned",
                                      "b_z.burn_age",
                                      "b_z.prop_burned:z.burn_age",
                                      "sd_study_area__Intercept",
                                      "sd_study_area:site__Intercept",
                                      "sd_study_area_zi__Intercept",
                                      "sd_study_area:site_zi__Intercept"),
                       model_list = prop_age_models,
                       model_type = "propburned_burnage")

### Summary of prop model coefficients
prop_age_coef <- make_coef_summary(prop_age_models, 
                                   coef = c("b_z.prop_burned","b_z.burn_age", "b_z.prop_burned:z.burn_age"), 
                                    term = c("z.prop_burned", "z.burn_age", "z.prop_burned:z.burn_age"))

prop_age_coef$coef_summary

conditional_effects(prop_age_models[[1]], effects = "z.prop_burned:z.burn_age", re_formula = NULL) ## lots of uncertainty, but suggests that moose detections are highest with more prop_burned and in oldest burns

# --------------------------------------
# Model 4: Prop_burned * burn_severity
# --------------------------------------
### Fit snow-free and snow models together

Snow_Free <-  run_moose_model(bf(Moose ~ z.prop_burned*z.mean_severity + (1|study_area/site) + offset(z.active_days), # formula for count process
                                 zi ~ (1|study_area/site) + offset(z.active_days)), # formula for zero-inflation process
                              df = sf_data,
                              adapt_delta = 0.99
)



Snow <- run_moose_model(bf(Moose ~ z.prop_burned*z.mean_severity + (1|study_area/site) + offset(z.active_days), # formula for count process
                           zi ~ (1|study_area/site) + offset(z.active_days)), # formula for zero-inflation process
                        df = sf_data,
                        adapt_delta = 0.99
)


## Combine in list and name models
prop_sev_models <- list(Snow_Free, Snow)

names(prop_sev_models) <- c("Snow_Free", "Snow")

summary(prop_sev_models[[1]])

### Generate and save model diagnostic and predictive check plots
save_diagnostic_plots(prop_sev_models, "propburned_burnseverity")

save_diagnostic_summary(prop_sev_models, "propburned_burnseverity")

### Save a summary of estimates based on posterior draws
save_posterior_summary(parameters = c("b_Intercept",
                                      "b_zi_Intercept",
                                      "b_z.prop_burned",
                                      "b_z.mean_severity",
                                      "b_z.prop_burned:z.mean_severity",
                                      "sd_study_area__Intercept",
                                      "sd_study_area:site__Intercept",
                                      "sd_study_area_zi__Intercept",
                                      "sd_study_area:site_zi__Intercept"),
                       model_list = prop_sev_models,
                       model_type = "propburned_burnseverity")

### Summary of prop model coefficients
prop_sev_coef <- make_coef_summary(prop_sev_models, 
                                   coef = c("b_z.prop_burned","b_z.mean_severity", "b_z.prop_burned:z.mean_severity"), 
                                   term = c("z.prop_burned", "z.mean_severity", "z.prop_burned:z.mean_severity"))

prop_sev_coef$coef_summary

#-------------------------------------
# Model 5: quadratic term for burn_age
# ------------------------------------


Snow_Free <-  run_moose_model(bf(Moose ~ z.burn_age + I(z.burn_age^2) + (1|study_area/site) + offset(z.active_days), # formula for count process
                                 zi ~ (1|study_area/site) + offset(z.active_days)), # formula for zero-inflation process
                              df = sf_data,
                              adapt_delta = 0.999
) # 1 divergent transition - resolved with delta 0.999


Snow <- run_moose_model(bf(Moose ~ z.burn_age + I(z.burn_age^2) + (1|study_area/site) + offset(z.active_days), # formula for count process
                           zi ~ (1|study_area/site) + offset(z.active_days)), # formula for zero-inflation process
                        df = snow_data,
                        adapt_delta = 0.99
) # no divergent transitions

## Combine in list and name models
quad_age_models <- list(Snow_Free, Snow)

names(quad_age_models) <- c("Snow_Free", "Snow")

summary(quad_age_models[[1]])

summary(quad_age_models[[2]])

### Generate and save model diagnostic and predictive check plots
save_diagnostic_plots(quad_age_models, "quad_age")

save_diagnostic_summary(quad_age_models, "quad_age")

### Save a summary of estimates based on posterior draws
as_draws_df(quad_age_models[[1]]) # confirm parameter names

save_posterior_summary(parameters = c("b_Intercept",
                                      "b_zi_Intercept",
                                      "b_z.burn_age",
                                      "b_Iz.burn_ageE2",
                                      "sd_study_area__Intercept",
                                      "sd_study_area:site__Intercept",
                                      "sd_study_area_zi__Intercept",
                                      "sd_study_area:site_zi__Intercept"),
                       model_list = quad_age_models,
                       model_type = "quad_age")

### Summary of prop model coefficients
quad_age_coef <- make_coef_summary(quad_age_models, 
                                   coef = c("b_z.burn_age", "b_Iz.burn_ageE2"), 
                                   term = c("z.burn_age", "Iz.burn_ageE2"))

quad_age_coef$coef_summary

# -------------------------------------------------
# Model 6: Prop_burned * burn_severity * burn_age
# -------------------------------------------------
### Fit snow-free and snow models together


Snow_Free <-  run_moose_model(bf(Moose ~ z.prop_burned*z.burn_age*z.mean_severity + (1|study_area/site) + offset(z.active_days), # formula for count process
                                 zi ~ (1|study_area/site) + offset(z.active_days)), # formula for zero-inflation process
                              df = sf_data,
                              adapt_delta = 0.99
) # no divergent transitions


Snow <- run_moose_model(bf(Moose ~ z.prop_burned*z.burn_age*z.mean_severity + (1|study_area/site) + offset(z.active_days), # formula for count process
                           zi ~ (1|study_area/site) + offset(z.active_days)), # formula for zero-inflation process
                        df = snow_data,
                        adapt_delta = 0.999
) # no divergent transitions warning, but output shows 1 divergent transition and weird residuals


## Combine in list and name models
tri_interact_models <- list(Snow_Free, Snow)

names(tri_interact_models) <- c("Snow_Free", "Snow")


summary(tri_interact_models[[2]])

conditional_effects(tri_interact_models[[1]], effects = "z.prop_burned:z.mean_severity")

### Generate and save model diagnostic and predictive check plots
save_diagnostic_plots(tri_interact_models, "3way_interaction")

save_diagnostic_summary(tri_interact_models, "3way_interaction")

### Save a summary of estimates based on posterior draws
as_draws_df(tri_interact_models[[1]]) # confirm parameter names

save_posterior_summary(parameters = c("b_Intercept",
                                      "b_zi_Intercept",
                                      "b_z.prop_burned",
                                      "b_z.burn_age",
                                      "b_z.mean_severity",
                                      "b_z.prop_burned:z.mean_severity",
                                      "b_z.prop_burned:z.burn_age",
                                      "b_z.burn_age:z.mean_severity",
                                      "sd_study_area__Intercept",
                                      "sd_study_area:site__Intercept",
                                      "sd_study_area_zi__Intercept",
                                      "sd_study_area:site_zi__Intercept"),
                       model_list = tri_interact_models,
                       model_type = "3way_interaction")

### Summary of prop model coefficients
tri_interact_coef <- make_coef_summary(tri_interact_models, 
                                   coef = c("b_z.prop_burned",
                                            "b_z.burn_age",
                                            "b_z.mean_severity",
                                            "b_z.prop_burned:z.mean_severity",
                                            "b_z.prop_burned:z.burn_age",
                                            "b_z.burn_age:z.mean_severity"), 
                                   term = c("z.prop_burned",
                                            "z.burn_age",
                                            "z.mean_severity",
                                            "z.prop_burned:z.mean_severity",
                                            "z.prop_burned:z.burn_age",
                                            "z.burn_age:z.mean_severity"))

tri_interact_coef$coef_summary

# -------------------------------------------------
# Model 7: Burn_severity
# -------------------------------------------------
### Fit snow-free and snow models together


Snow_Free <-  run_moose_model(bf(Moose ~ z.mean_severity + (1|study_area/site) + offset(z.active_days), # formula for count process
                                 zi ~ (1|study_area/site) + offset(z.active_days)), # formula for zero-inflation process
                              df = sf_data,
                              adapt_delta = 0.99
) ## ran smoothly


Snow <- run_moose_model(bf(Moose ~ z.mean_severity + (1|study_area/site) + offset(z.active_days), # formula for count process
                           zi ~ (1|study_area/site) + offset(z.active_days)), # formula for zero-inflation process
                        df = snow_data,
                        adapt_delta = 0.99
) ## ran smoothly


## Combine in list and name models
burn_sev_models <- list(Snow_Free, Snow)

names(burn_sev_models) <- c("Snow_Free", "Snow")

summary(burn_sev_models[[2]])

coef_over_zero(burn_sev_models, "z.mean_severity") # returned NaN...not sure why

coef_under_zero(burn_sev_models, "z.mean_severity")


### Generate and save model diagnostic and predictive check plots
save_diagnostic_plots(burn_sev_models, "burn_sev")

save_diagnostic_summary(burn_sev_models, "burn_sev")

### Save a summary of estimates based on posterior draws
save_posterior_summary(parameters = c("b_Intercept",
                                      "b_zi_Intercept",
                                      "b_z.mean_severity",
                                      "sd_study_area__Intercept",
                                      "sd_study_area:site__Intercept",
                                      "sd_study_area_zi__Intercept",
                                      "sd_study_area:site_zi__Intercept"),
                       model_list = burn_sev_models,
                       model_type = "burn_sev")

### Summary of burn_sev model coefficients
burn_sev_coef <- make_coef_summary(burn_sev_models, coef = "b_z.mean_severity", term = "z.mean_severity")

glimpse(burn_sev_coef$coef_draws)

burn_sev_coef$coef_summary



#--------------------------------------------------------------------
# Model 8: quadratic term for burn_age with prop_burned interaction
# -------------------------------------------------------------------


Snow_Free <-  run_moose_model(bf(Moose ~ z.prop_burned*z.burn_age + z.prop_burned*I(z.burn_age^2) + (1|study_area/site) + offset(z.active_days), # formula for count process
                                 zi ~ (1|study_area/site) + offset(z.active_days)), # formula for zero-inflation process
                              df = sf_data,
                              adapt_delta = 0.999
) ## no warnings given (except NA warning)


Snow <- run_moose_model(bf(Moose ~ z.prop_burned*z.burn_age + z.prop_burned*I(z.burn_age^2) + (1|study_area/site) + offset(z.active_days), # formula for count process
                           zi ~ (1|study_area/site) + offset(z.active_days)), # formula for zero-inflation process
                        df = snow_data,
                        adapt_delta = 0.99
)

## Combine in list and name models
quad_age_int_models <- list(Snow_Free, Snow)

names(quad_age_int_models) <- c("Snow_Free", "Snow")

summary(quad_age_int_models[[1]])

summary(quad_age_int_models[[2]])

### Generate and save model diagnostic and predictive check plots
save_diagnostic_plots(quad_age_int_models, "quad_age_int")

save_diagnostic_summary(quad_age_int_models, "quad_age_int")

### Save a summary of estimates based on posterior draws
as_draws_df(quad_age_int_models[[1]]) # confirm parameter names

save_posterior_summary(parameters = c("b_Intercept",
                                      "b_zi_Intercept",
                                      "b_z.prop_burned",
                                      "b_z.burn_age",
                                      "b_Iz.burn_ageE2",
                                      "b_z.prop_burned:z.burn_age",
                                      "b_z.prop_burned:Iz.burn_ageE2",
                                      "sd_study_area__Intercept",
                                      "sd_study_area:site__Intercept",
                                      "sd_study_area_zi__Intercept",
                                      "sd_study_area:site_zi__Intercept"),
                       model_list = quad_age_int_models,
                       model_type = "quad_age_int")

### Summary of prop model coefficients
quad_age_int_coef <- make_coef_summary(quad_age_int_models, 
                                   coef = c("b_z.prop_burned",
                                            "b_z.burn_age",
                                            "b_Iz.burn_ageE2",
                                            "b_z.prop_burned:z.burn_age",
                                            "b_z.prop_burned:Iz.burn_ageE2"), 
                                   term = c("z.prop_burned",
                                            "z.burn_age",
                                            "Iz.burn_ageE2",
                                            "z.prop_burned:z.burn_age",
                                            "z.prop_burned:Iz.burn_ageE2"))

quad_age_int_coef$coef_summary




# ------------------------------------
# Combined coefficient plot
# ------------------------------------

## Combine all coefficient draws and summaries 
coef_draws <- bind_rows(
  burned_coef$coef_draws       |> mutate(model = "Burned (binary)"),
  prop_coef$coef_draws         |> mutate(model = "Burned (proportion)"),
  prop_age_coef$coef_draws     |> mutate(model = "Proportion*Age"),
  prop_sev_coef$coef_draws     |> mutate(model = "Proportion*Severity"),
  tri_interact_coef$coef_draws |> mutate(model = "Proportion*Severity*Age"),
  quad_age_coef$coef_draws     |> mutate(model = "Quadratic Age"),
  burn_sev_coef$coef_draws     |> mutate(model = "Severity"),
  quad_age_int_coef$coef_draws |> mutate(model = "Proportion*QuadAg")
)

coef_summary <- bind_rows(
  burned_coef$coef_summary       |> mutate(model = "Burned (binary)"),
  prop_coef$coef_summary         |> mutate(model = "Burned (proportion)"),
  prop_age_coef$coef_summary     |> mutate(model = "Proportion*Age"),
  prop_sev_coef$coef_summary     |> mutate(model = "Proportion*Severity"),
  tri_interact_coef$coef_summary |> mutate(model = "Proportion*Severity*Age"),
  quad_age_coef$coef_summary     |> mutate(model = "Quadratic Age"),
  burn_sev_coef$coef_summary     |> mutate(model = "Severity"),
  quad_age_int_coef$coef_summary |> mutate(model = "Proportion*QuadAge")
)


## Order coefficients by model, coef, and season
coef_summary <- coef_summary |>
  arrange(model, term, season)


coef_draws <- coef_draws |>
  left_join(
    coef_summary |>
      distinct(model, term),
    by = c("model", "term")
  )

glimpse(coef_summary)
glimpse(coef_draws)

### Coefficient plots, faceted by model

## All models together
coef_plot <- make_coefficient_plot(coef_summary)
win.graph()
coef_plot

### Save plot
ggsave(
  "figures/Moose_models/All_model_coef_posterior_estimates.png",
  coef_plot,
  width = 8,
  height = 12,
  dpi = 300
)

### Plot single variable models only
table(coef_summary$model)

sing_var_summ <- coef_summary |> filter(model == "Burned (proportion)" |
                                          model == "Quadratic Age" |
                                          model == "Severity")

sing_var_plot <- make_coefficient_plot(sing_var_summ)
sing_var_plot
ggsave(
  "figures/Moose_models/Single_variable_models_posterior_estimates.png",
  sing_var_plot,
  width = 8,
  height = 12,
  dpi = 300
)

## Plot 3-way interaction model alone
tri_way_summ <- coef_summary |> filter(model == "Proportion*Severity*Age")
tri_way_plot <- make_coefficient_plot(tri_way_summ)

win.graph()
tri_way_plot

ggsave(
  "figures/Moose_models/Three_way_interaction_posterior_estimates.png",
  tri_way_plot,
  width = 8,
  height = 12,
  dpi = 300
)

## Compare prop_burned, prop*sev, and prop*quadage
table(coef_summary$model)

int_models_summ <- coef_summary |> filter(model == "Burned (proportion)" |
                                          model == "Proportion*QuadAge" |
                                          model == "Proportion*Severity")

int_models_plot <- make_coefficient_plot(int_models_summ)
win.graph()
int_models_plot

##
ggsave(
  "figures/Moose_models/Core_model_comparison_posterior_estimates.png",
  int_models_plot,
  width = 8,
  height = 12,
  dpi = 300
)


## Calculating proportion of posterior draws greater or less than zero
save_hyp_test(quad_age_int_coef, "quad_age_int")
save_hyp_test(prop_sev_coef, "propburned_burnseverity")
save_hyp_test(prop_coef, "propburned")


#---------------------------
# Examining interactions
#---------------------------



##### Coefficient comparisons using violin plots ####
### Violin plot comparing seasonal effect of burned areas
burned_coef_violin <- ggplot(
  burned_coef$coef_draws,
  aes(
    x = season,
    y = estimate,
    fill = season,
    colour = season
  )
) +
  
  geom_violin(
    alpha = 0.5,
    linewidth = 0.8,
    width = 0.8
  ) +
  
  ## 95% credible interval
  geom_linerange(
    data = burned_coef_draws$coef_summary,
    inherit.aes = FALSE,
    aes(
      x = season,
      ymin = l95,
      ymax = u95,
      colour = season,
    ),
    linewidth = 0.8
  ) +
  
  ## 50% credible interval (thicker)
  geom_linerange(
    data = burned_coef$coef_summary,
    inherit.aes = FALSE,
    aes(
      x = season,
      ymin = l50,
      ymax = u50,
      colour = season,
    ),
    linewidth = 2
  ) +
  
  ## Mean estimate
  geom_point(
    data = burned_coef_draws$coef_summary,
    aes(y = mean,
        colour = season),
    size = 4
  ) +
  
  geom_hline(
    yintercept = 0,
    linetype = "dashed"
  ) +
  
  scale_fill_manual(
    values = c(
      "Snow_Free" = "salmon",
      "Snow" = "steelblue"
    )
  ) +
  
  scale_colour_manual(
    values = c(
      "Snow_Free" = "salmon",
      "Snow" = "steelblue"
    )
  ) +
  
  labs(
    x = NULL,
    y = "Posterior estimate (log scale)"
  ) +
  
  theme_classic(base_size = 14) +
  
  theme(
    legend.position = "none",
    axis.title.y = element_text(face = "bold"),
    axis.text = element_text(colour = "black")
  )

burned_coef_violin

ggsave(
  "figures/Moose_models/Burned_Seasonal_posterior_estimates.png",
  burned_coef_violin,
  width = 8,
  height = 5,
  dpi = 300
)


#### Plot conditional effects, both with and without accounting for variation in random effects ####

# First, plot predicted effect of burn without group variation
## Combine conditional effects dataframes
ce_all <- map_dfr(
  
  names(burned_models),
  
  function(mod_name) {
    
    conditional_effects(
      burned_models[[mod_name]]
    )$burned |>
      
      mutate(
        Season = mod_name
      )
    
  }
  
)

head(ce_all)

## Then plot conditional effects together
ce_compare <- ggplot(
  ce_all,
  aes(
    x = factor(
      burned,
      levels = c(0, 1),
      labels = c("Unburned", "Burned")
    ),
    y = estimate__,
    colour = Season
  )
) +
  geom_pointrange(
    aes(
      ymin = lower__,
      ymax = upper__
    ),
    position = position_dodge(width = 0.4),
    linewidth = 0.8
  ) +
  
  scale_colour_manual(
    values = c(
      "Snow_Free" = "salmon",
      "Snow" = "steelblue") 
  ) +
  labs(
    x = NULL,
    y = "Predicted moose detections",
    colour = "Season",
    title = "Without Group Variation"
  ) +
  
  theme_classic(base_size = 14) +
  
  theme(
    axis.title.y = element_text(face = "bold"),
    axis.text = element_text(colour = "black"),
    title = element_text(size = 18)
  )

win.graph()
ce_compare ## Shows that predicted moose detections are higher in burned areas in both seasons, and higher in snow-free than snow (expected)



### Including group variation
ce_all_groupvar <- map_dfr(
  
  names(burned_models),
  
  function(mod_name) {
    
    conditional_effects(
      burned_models[[mod_name]],
      re_formula = NULL, # includes variation attributable to variation between study areas and sites
    )$burned |>
      
      mutate(
        Season = mod_name
      )
    
  }
  
)

head(ce_all_groupvar)

## Then plot conditional effects together
ce_groupvar_compare <- ggplot(
  ce_all_groupvar,
  aes(
    x = factor(
      burned,
      levels = c(0, 1),
      labels = c("Unburned", "Burned")
    ),
    y = estimate__,
    colour = Season
  )
) +
  geom_pointrange(
    aes(
      ymin = lower__,
      ymax = upper__
    ),
    position = position_dodge(width = 0.4),
    linewidth = 0.8
  ) +
  scale_colour_manual(
    values = c(
      "Snow_Free" = "salmon",
      "Snow" = "steelblue") 
  ) +
  labs(
    x = NULL,
    y = "Predicted moose detections",
    colour = "Season",
    title = "With Group Variation"
  ) +
  
  theme_classic(base_size = 14) +
  
  theme(
    axis.title.y = element_text(face = "bold"),
    axis.text = element_text(colour = "black"),
    title = element_text(size = 18)
  )

win.graph()
ce_groupvar_compare

ce_plots <- ce_compare + ce_groupvar_compare

ce_plots

ggsave(
  "figures/Moose_models/Burned_Seasonal_conditional_effects.png",
  ce_plots,
  width = 8,
  height = 5,
  dpi = 300
)

#### Violin plot comparing seasonal effect of prop_burned ####
prop_coef_violin <- ggplot(
  prop_coef$coef_draws,
  aes(
    x = season,
    y = estimate,
    fill = season,
    colour = season
  )
) +
  
  geom_violin(
    alpha = 0.5,
    linewidth = 0.8,
    width = 0.8
  ) +
  
  ## 95% credible interval
  geom_linerange(
    data = prop_coef$coef_summary,
    inherit.aes = FALSE,
    aes(
      x = season,
      ymin = l95,
      ymax = u95,
      colour = season,
    ),
    linewidth = 0.8
  ) +
  
  ## 50% credible interval (thicker)
  geom_linerange(
    data = prop_coef$coef_summary,
    inherit.aes = FALSE,
    aes(
      x = season,
      ymin = l50,
      ymax = u50,
      colour = season,
    ),
    linewidth = 2
  ) +
  
  ## Mean estimate
  geom_point(
    data = prop_coef$coef_summary,
    aes(y = mean,
        colour = season),
    size = 4
  ) +
  
  geom_hline(
    yintercept = 0,
    linetype = "dashed"
  ) +
  
  scale_fill_manual(
    values = c(
      "Snow_Free" = "salmon",
      "Snow" = "steelblue"
    )
  ) +
  
  scale_colour_manual(
    values = c(
      "Snow_Free" = "salmon",
      "Snow" = "steelblue"
    )
  ) +
  
  labs(
    x = NULL,
    y = "Posterior estimate (log scale)"
  ) +
  
  theme_classic(base_size = 14) +
  
  theme(
    legend.position = "none",
    axis.title.y = element_text(face = "bold"),
    axis.text = element_text(colour = "black")
  )

prop_coef_violin

ggsave(
  "figures/Moose_models/Propburned_Seasonal_posterior_estimates.png",
  prop_coef_violin,
  width = 8,
  height = 5,
  dpi = 300
)


## What is the posterior probability that the the burned parameter is > 0 in both models??
coef_over_zero(prop_models, "b_z.prop_burned")

##  season    parameter       prob_gt_zero
##  <chr>     <chr>                  <dbl>
##1 Snow_Free b_z.prop_burned         99.9
##2 Snow      b_z.prop_burned         99.7

###############

### Plot conditional effects with group variation

prop_models[[1]]$data

# First, plot predicted effect of prop burn without group variation
## Combine conditional effects dataframes
ce_all <- map_dfr(
  
  names(prop_models),
  
  function(mod_name) {
    
    conditional_effects(
      prop_models[[mod_name]]
    )$z.prop_burned |>
      
      mutate(
        Season = mod_name
      )
    
  }
  
)

head(ce_all)

## Then plot conditional effects together
ce_compare <- ggplot(
  ce_all,
  aes(
    x = z.prop_burned,
    y = estimate__,
    colour = Season,
    fill = Season
  )
) +
  ## add credible intervals
  geom_ribbon(
    aes(
      ymin = lower__,
      ymax = upper__
    ),
    alpha = 0.2,
    colour = NA
  ) + 
  ## add regression line
  geom_line(
    linewidth = 1
  ) +
  
  scale_colour_manual(
    values = c(
      "Snow_Free" = "salmon",
      "Snow" = "steelblue") 
  ) +
  scale_fill_manual(
    values = c(
      "Snow_Free" = "salmon",
      "Snow" = "steelblue"
    )
  ) +
  
  labs(
    x = "Scaled proportion burned",
    y = "Predicted moose detections",
    colour = "Season",
    fill = "Season",
    title = "Without Group Variation"
  ) +
  
  theme_classic(base_size = 14) +
  
  theme(
    axis.title.y = element_text(face = "bold"),
    axis.text = element_text(colour = "black"),
    title = element_text(size = 18)
  )

win.graph()
ce_compare ## Shows that predicted moose detections are higher in burned areas in both seasons, and higher in snow-free than snow (expected)



### Including group variation
ce_all_groupvar <- map_dfr(
  
  names(prop_models),
  
  function(mod_name) {
    
    conditional_effects(
      prop_models[[mod_name]],
      re_formula = NULL, # includes variation attributable to variation between study areas and sites
    )$z.prop_burned |>
      
      mutate(
        Season = mod_name
      )
    
  }
  
)

head(ce_all_groupvar)

## Then plot conditional effects together
ce_groupvar_compare <- ggplot(
  ce_all_groupvar,
  aes(
    x = z.prop_burned,
    y = estimate__,
    colour = Season,
    fill = Season
  )
) +
  ## add credible intervals
  geom_ribbon(
    aes(
      ymin = lower__,
      ymax = upper__
    ),
    alpha = 0.2,
    colour = NA
  ) + 
  ## add regression line
  geom_line(
    linewidth = 1
  ) +
  
  scale_colour_manual(
    values = c(
      "Snow_Free" = "salmon",
      "Snow" = "steelblue") 
  ) +
  scale_fill_manual(
    values = c(
      "Snow_Free" = "salmon",
      "Snow" = "steelblue"
    )
  ) +
  
  labs(
    x = "Scaled proportion burned",
    y = "Predicted moose detections",
    colour = "Season",
    fill = "Season",
    title = "With Group Variation"
  ) +
  
  theme_classic(base_size = 14) +
  
  theme(
    axis.title.y = element_text(face = "bold"),
    axis.text = element_text(colour = "black"),
    title = element_text(size = 18)
  )

win.graph()
ce_groupvar_compare

ce_plots <- ce_compare + ce_groupvar_compare

ce_plots

ggsave(
  "figures/Moose_models/Scaled_propburned_Seasonal_conditional_effects.png",
  ce_plots,
  width = 8,
  height = 5,
  dpi = 300
)

### Plots are displaying predictions on scaled proportion x-axis. Need to back-transform the estimated mean and SD first, but I might need to calculate them from posterior draws instead of the model summary??



