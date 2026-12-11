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
      "figures/Moose_models/",
      mod_name, "_", model_type,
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
      mod_name, "_", model_type, 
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
  
  names(burned_models),
  
  function(mod_name) {
    
    mod <- burned_models[[mod_name]]
    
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
make_coef_summary <- function(model_list, coef, term) { #coef is the fixed effect to be extracted as a character string, term is the coef name (as character string) to be used in the summary
  
  ## First extract posterior draws
  coef_draws <- map_dfr(
    
    names(model_list),
    
    function(mod_name) {
      
      model_list[[mod_name]] |>
        gather_draws(
          b_Intercept,
          !!sym(coef) # sym calls the parameter from the character string provided
        ) |>
        mutate(
          season = mod_name,
          estimate = .value
        ) |>
        filter(.variable == coef) |>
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
    mutate(term = term)
  
  ## Save both draws and summary in a list
  list(
    coef_draws = coef_draws,
    coef_summary = coef_summary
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
  

### Coefficient comparisons using violin plots
# Generate draws and summary
burned_coef_draws <- make_coef_summary(burned_models, 
                                       coef = "b_burned1",
                                       term = "burned")

burned_coef_draws$coef_summary
burned_coef_draws$coef_draws


### Violin plot comparing seasonal effect of burned areas (not yet turned into a function as I may combine into one big plot)
burned_coef_violin <- ggplot(
  burned_coef_draws$coef_draws,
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
    data = burned_coef_draws$coef_summary,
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


### Plot conditional effects, both with and without accounting for variation in random effects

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



## posterior hypothesis testing - what is the posterior probability that the parameter for burned is > 0?
sfburned_post_samples <- as_draws_df(burned_models[[1]])
snowburned_post_samples <- as_draws_df(burned_models[[2]])

glimpse(sfburned_post_samples) ## b_burned1

## proportion of samples > 0 in snow-free model
length(which(sfburned_post_samples$b_burned1 > 0))/ length(sfburned_post_samples$b_burned1) * 100
## 99.5%

length(which(snowburned_post_samples$b_burned1 > 0))/ length(snowburned_post_samples$b_burned1) * 100
## 100%



#### Model 2: proportion burned ####

## Univariate fixed effect of proportion burned, with nested random intercept in count and zero process

## keep same priors, should work for other models
### Fit snow-free and snow burned models, then combine in a list (this way they can be re-run separately and summarized together)

Snow_Free <-  brm(bf(Moose ~ z.prop_burned + (1|study_area/site) + offset(z.active_days), # formula for count process
                     zi ~ (1|study_area/site) + offset(z.active_days)), # formula for zero-inflation process
                  data = sf_data,
                  family = zero_inflated_negbinomial(),
                  prior = prior_burned,
                  iter = 4000,
                  warmup = 2000,
                  control = list(adapt_delta = 0.97),
                  seed = 1234
) ## ran with no divergences!


Snow <-  brm(bf(Moose ~ z.prop_burned + (1|study_area/site) + offset(z.active_days), # formula for count process
                zi ~ (1|study_area/site) + offset(z.active_days)), # formula for zero-inflation process
             data = snow_data,
             family = zero_inflated_negbinomial(),
             prior = prior_burned,
             iter = 4000,
             warmup = 2000,
             control = list(adapt_delta = 0.97),
             seed = 1234
) ## also ran smoothly :)

## Combine in list and name models
prop_models <- list(Snow_Free, Snow)

names(prop_models) <- c("Snow_Free", "Snow")

names(prop_models)


### Generate and save model diagnostic and predictive check plots
for(mod_name in names(prop_models)) {
  
  mod <- prop_models[[mod_name]]
  
  ## MCMC diagnostics
  p1 <- mcmc_plot(mod, type = "trace") ## trace plot
  p2 <- mcmc_plot(mod, type = "hist") ## posterior distribution of parameters
  p3 <- mcmc_plot(mod, type = "rhat") ## Rhat
  p4 <- mcmc_plot(mod, type = "neff") ## Effective sample size
  
  mcmc_panel <- (p1 / p2) | (p3 / p4)
  
  ggsave(
    filename = paste0(
      "figures/Moose_models/",
      mod_name,
      "_propburned_mcmc.png"
    ),
    plot = mcmc_panel,
    width = 12,
    height = 10,
    dpi = 300
  )
  
  message("Saved: ", normalizePath(paste0(
    "figures/Moose_models/",
    mod_name,
    "_propburned_mcmc.png"
  )))
  
  ## Posterior predictive checks
  p5 <- pp_check(mod, type = "dens_overlay") + theme_classic(base_size = 14)## Density overlay of predicted and observed detections
  p6 <- pp_check(mod, type = "error_scatter_avg") + theme_classic(base_size = 14) ## Residuals plot
  
  pp_panel <- p5 | p6
  
  ggsave(
    filename = paste0(
      "figures/Moose_models/",
      mod_name,
      "_propburned_ppcheck.png"
    ),
    plot = pp_panel,
    width = 12,
    height = 10,
    dpi = 300
  )
  
  message("Saved: ", normalizePath(paste0(
    "figures/Moose_models/",
    mod_name,
    "_propburned_ppcheck.png"
  )))
  
}



### Save a summary of model diagnostics
diag_summary <- map_dfr(
  
  names(prop_models),
  
  function(mod_name) {
    
    mod <- prop_models[[mod_name]]
    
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
write.csv(diag_summary,
          "output/model_summaries/Moose_models/propburned_model_diagnostic_summary.csv",
          row.names = FALSE)


### Save a summary of estimates based on posterior draws

glimpse(as.data.frame(prop_models[[1]]))

# list parameters for which to extract posteriors
base_labels <- c(
  "b_Intercept",
  "b_zi_Intercept",
  "b_z.prop_burned",
  "sd_study_area__Intercept",
  "sd_study_area:site__Intercept",
  "sd_study_area_zi__Intercept",
  "sd_study_area:site_zi__Intercept"
)

## Create dataframe of combined summary estimates for parameters in base_labels
effect_df <- purrr::imap_dfr(
  prop_models,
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
  effect_df,
  "output/model_summaries/Moose_models/prop_model_parameter_estimates.csv"
)

### Coefficient comparisons using violin plots


## extract posterior draws for intercept and burned parameters
prop_coef_draws <- map_dfr(
  
  names(prop_models),
  
  function(mod_name) {
    
    prop_models[[mod_name]] |>
      
      spread_draws(b_Intercept, b_z.prop_burned) |>
      
      pivot_longer(
        cols = starts_with("b_"),
        names_to = "term",
        values_to = "estimate"
      ) |>
      
      mutate(
        season = mod_name,
        term = recode(
          term,
          b_Intercept = "Intercept",
          b_z.prop_burned = "z.prop_burned"
        )
      )
    
  }
  
)

head(prop_coef_draws)

## Calculate mean and quantiles

prop_coef_summary <- prop_coef_draws |>
  filter(term == "z.prop_burned") |>
  group_by(season) |>
  summarise(
    mean = mean(estimate),
    
    l95 = quantile(estimate, 0.025),
    u95 = quantile(estimate, 0.975),
    
    l50 = quantile(estimate, 0.25),
    u50 = quantile(estimate, 0.75),
    
    .groups = "drop"
  )

prop_coef_summary

### Violin plot comparing seasonal effect of burned areas
prop_coef_violin <- ggplot(
  prop_coef_draws |> filter(term == "z.prop_burned"),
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
    data = prop_coef_summary,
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
    data = prop_coef_summary,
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
    data = prop_coef_summary,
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
  "figures/Moose_models/Burned_Seasonal_posterior_estimates.png",
  burned_coef_violin,
  width = 8,
  height = 5,
  dpi = 300
)

##########

### Plot conditional effects, both with and without accounting for variation in random effects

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




##### Model 3: Prop_burned * burn_age
### Fit snow-free and snow models together

### Fit snow-free and snow burned models, then combine in a list (this way they can be re-run separately and summarized together)

Snow_Free <-  brm(bf(Moose ~ z.prop_burned*z.burn_age + (1|study_area/site) + offset(z.active_days), # formula for count process
                     zi ~ (1|study_area/site) + offset(z.active_days)), # formula for zero-inflation process
                  data = sf_data,
                  family = zero_inflated_negbinomial(),
                  prior = prior_burned,
                  iter = 4000,
                  warmup = 2000,
                  control = list(adapt_delta = 0.99),
                  seed = 1234
) ## no divergences!!


Snow <-  brm(bf(Moose ~ z.prop_burned*z.burn_age + (1|study_area/site) + offset(z.active_days), # formula for count process
                zi ~ (1|study_area/site) + offset(z.active_days)), # formula for zero-inflation process
             data = snow_data,
             family = zero_inflated_negbinomial(),
             prior = prior_burned,
             iter = 4000,
             warmup = 2000,
             control = list(adapt_delta = 0.99),
             seed = 1234
) ## also all clear :D

## Combine in list and name models
prop_age_models <- list(Snow_Free, Snow)

names(prop_age_models) <- c("Snow_Free", "Snow")

summary(prop_age_models[[1]])

conditional_effects(prop_age_models[[1]], effects = "z.burn_age", re_formula = NULL) ## lots of uncertainty, but suggests that moose detections are highest with more prop_burned and in oldest burns

##### Model 4: Prop_burned * burn_severity
### Fit snow-free and snow models together

Snow_Free <-  brm(bf(Moose ~ z.prop_burned*z.mean_severity + (1|study_area/site) + offset(z.active_days), # formula for count process
                     zi ~ (1|study_area/site) + offset(z.active_days)), # formula for zero-inflation process
                  data = sf_data,
                  family = zero_inflated_negbinomial(),
                  prior = prior_burned,
                  iter = 4000,
                  warmup = 2000,
                  control = list(adapt_delta = 0.99),
                  seed = 1234
)


Snow <-  brm(bf(Moose ~ z.prop_burned*z.mean_severity + (1|study_area/site) + offset(z.active_days), # formula for count process
                zi ~ (1|study_area/site) + offset(z.active_days)), # formula for zero-inflation process
             data = snow_data,
             family = zero_inflated_negbinomial(),
             prior = prior_burned,
             iter = 4000,
             warmup = 2000,
             control = list(adapt_delta = 0.99),
             seed = 1234
)

## Combine in list and name models
prop_sev_models <- list(Snow_Free, Snow)

names(prop_sev_models) <- c("Snow_Free", "Snow")

summary(prop_sev_models[[1]])

#### Model 4: quadratic term for burn_age ####
Snow_Free <-  brm(bf(Moose ~ z.burn_age + I(z.burn_age^2) + (1|study_area/site) + offset(z.active_days), # formula for count process
                     zi ~ (1|study_area/site) + offset(z.active_days)), # formula for zero-inflation process
                  data = sf_data,
                  family = zero_inflated_negbinomial(),
                  prior = prior_burned,
                  iter = 4000,
                  warmup = 2000,
                  control = list(adapt_delta = 0.999),
                  seed = 1234
) # 1 divergent transition - resolved with delta 0.999


Snow <-  brm(bf(Moose ~ z.burn_age + I(z.burn_age^2) + (1|study_area/site) + offset(z.active_days), # formula for count process
                zi ~ (1|study_area/site) + offset(z.active_days)), # formula for zero-inflation process
             data = snow_data,
             family = zero_inflated_negbinomial(),
             prior = prior_burned,
             iter = 4000,
             warmup = 2000,
             control = list(adapt_delta = 0.99),
             seed = 1234
) # no divergent transitions

## Combine in list and name models
quad_age_models <- list(Snow_Free, Snow)

names(quad_age_models) <- c("Snow_Free", "Snow")

summary(quad_age_models[[1]])

summary(quad_age_models[[2]])

bayes_R2(quad_age_models[[2]])


##### Model 5: Prop_burned * burn_severity * burn_age
### Fit snow-free and snow models together






