##########################################
## 08_caribou_models.R
## Modelling caribou detections as a function of wildfire variables in snow and snow-free seasons
## Started on Dec 1, 2026 by Erin Tattersall
## Data: NWTBM camera data
#########################################

#---------------------------------
# Prepare environment and data
#---------------------------------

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

glimpse(all_data)
summary(all_data) #fire year, burn_age, mean and max severity have NAs, centered and scaled

## Create occurrence data from total detections
# list of species names
sp_list <- c("Bison", "Moose", "Muskox", "Woodland.Caribou", "Snowshoe.Hare",
             "Ptarmigans", "Rock.Ptarmigan", "Ruffed.Grouse", "Sharptailed.Grouse", "Spruce.Grouse", "Willow.Ptarmigan")
sp_list[1]

## Convert all detections to occurrences
occ_data <- all_data |>
    mutate(across(all_of(sp_list), ~ as.integer(. > 0)))


glimpse(occ_data)
summary(occ_data)

## Filter for only woodland caribou study areas - Edehzhie, Sambaa K'e, and Norman Wells
table(occ_data$study_area)
occ_data <- occ_data |> filter(study_area == "Edéhzhíe" |
                               study_area == "SambaaK'e" |
                               study_area == "NormanWells")


## Divide into seasonal datasets
snow_data <- occ_data |> filter(season == "snow")
sf_data <- occ_data |> filter(season == "snow-free")

table(levels(sf_data$study_area))

#-------------------------------
# Set predictor prior
#-------------------------------
## set weakly informative prior for predictor variables, leave defaults for others
## remember priors are in log space (so exponential is the true effect)
prior_burned <- c(
  prior(normal(0, 10),         class = "b")       # slope on burned - expected to be centered on 0 with moderate variance
)

## Draw from the prior distribution based on the model
mod_prior_only <- brm(Woodland.Caribou ~ burned + (1|study_area/site) + offset(z.active_days),
                      family = bernoulli(),
                      data = sf_data,
                      prior = prior_burned,
                      seed = 1234,
                      iter = 4000,
                      warmup = 2000,
                      control = list(adapt_delta = 0.96),
                      sample_prior = "only"
)

# New data for prediction
new_burned   <- data.frame(burned = c("0", "1"), 
                           z.active_days = seq(-3,3, length.out = 271), 
                           study_area = sf_data$study_area,
                           site = sf_data$site)

# Predict y across new burned data observed (this makes less sense for binary data)
prior_y  <- posterior_predict(mod_prior_only, 
                              newdata = new_burned, 
                              draws = 200,
                              allow_new_levels = TRUE)

# What does the prior imply for caribou?
range(prior_y) # 0s, 1s only


quantile(prior_y, c(0.05, 0.50, 0.95))
# 5% 50% 95% 
# 0   1   1


## Check prior distribution
mcmc_plot(mod_prior_only, type = "hist", bins = 30)

## check prior summary
prior_summary(mod_prior_only) 

## acceptably weakly informative prior


# --------------------------------
# Create summary and model functions
# --------------------------------

## Run model
run_species_model <- function(formula, df, adapt_delta, ...){ # arguments same as formula, data in brm Ellipsis = accepts other functions
  brm(formula = formula,
      data = df,
      family = bernoulli(),
      prior = prior_burned,
      iter = 4000,
      warmup = 2000,
      control = list(adapt_delta = adapt_delta, max_treedepth = 12),
      seed = 1234
  )
}

### Save diagnostics in new figures and output folders
# Create output directories if not already done
 # dir.create("figures/Caribou_models", recursive = TRUE, showWarnings = FALSE)
 # dir.create("output/model_summaries/Caribou_models", recursive = TRUE, showWarnings = FALSE)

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
      "figures/Caribou_models/", model_type,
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
    
    ## Posterior predictive checks - 
    pp_error <- pp_check(mod, type = "error_binned", ndraws = 10) +
      theme_classic(base_size = 14)

    
    pp_file <- paste0(
      "figures/Caribou_models/",
      model_type,
      "_", mod_name, 
      "_ppcheck.png"
    )
    
    ggsave(
      filename = pp_file,
      plot = pp_error,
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
    "output/model_summaries/Caribou_models/",
    model_type, "_", "model_diagnostic_summary.csv"),
    row.names = FALSE)
}

## Generate and save a summary of parameter estimates based on posterior draws
save_posterior_summary <- function(parameters, model_list, model_type){ ## parameters = list of parameters to extract
  
  # list parameters for which to extract posteriors
  base_labels <- parameters
  
  ## Create dataframe of combined summary estimates for parameters in base_labels
  effect_df <- imap_dfr(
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
      "output/model_summaries/Caribou_models/", 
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
      "output/model_summaries/Caribou_models/", 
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

# predicted effects plots function for single predictor on original scale
make_predicted_plot <- function(
    model_list, # list of 2 models named "Snow_Free" and "Snow"
    data, # df all_data with predictors on original scales
    effect, # focal predictor (to plot on x-axis) - original name of the predictor prior to scaling!
    response_label = "Predicted response", # Label for y-axis
    effect_label = effect, # Label for x-axis
    n_points = 100 # how many new data points to use in prediction data
) {
  
  # Original-scale means and sds
  effect_mean <- mean(data[[effect]], na.rm = TRUE)
  effect_sd   <- sd(data[[effect]], na.rm = TRUE)

  
  active_days_mean <- mean(data$active_days, na.rm = TRUE)
  active_days_sd   <- sd(data$active_days, na.rm = TRUE)
  
  # Sequence for focal predictor
  effect_vals <- seq(
    min(data[[effect]], na.rm = TRUE),
    max(data[[effect]], na.rm = TRUE),
    length.out = n_points
  )

  # Construct names of scaled variables
  z_effect <- paste0("z.", effect)
  
  # Prediction grid
  pred_grid <- expand.grid(
    effect_value = effect_vals,
    active_days = mean(data$active_days, na.rm = TRUE)
  ) |>
    mutate(
      !!effect := effect_value,
      
      !!z_effect :=
        (effect_value - effect_mean) / effect_sd,
      
      z.active_days =
        (active_days - active_days_mean) /
        active_days_sd
    ) |>
    select(-effect_value)
  
  # Posterior predictions
  pred_draws <- map2_dfr(
    model_list,
    names(model_list),
    \(mod, season) {
      
      epred_draws(
        mod,
        newdata = pred_grid,
        re_formula = NA
      ) |>
        mutate(
          season = season
        )
    }
    
  )
  # Summaries
  pred_summary <- pred_draws |>
    group_by(
      season,
      .data[[effect]]
    ) |>
    summarise(
      mean = mean(.epred),
      lower = quantile(.epred, 0.025),
      upper = quantile(.epred, 0.975),
      .groups = "drop"
    )
  
  # Plot
  p <- ggplot(
    pred_summary,
    aes(
      x = .data[[effect]],
      y = mean
    )
  ) +
    geom_ribbon(
      aes(
        ymin = lower,
        ymax = upper
      ),
      alpha = 0.15
    ) +
    geom_line(
      linewidth = 1
    ) +
    facet_wrap(
      ~season,
      ncol = 2
    ) +
    scale_colour_manual(
      values = c(
        "#0072B2"
      )
    ) +
    scale_fill_manual(
      values = c(
        "#0072B2"
      )
    ) +
    labs(
      x = effect_label,
      y = response_label
    ) +
    theme_classic(base_size = 14)
  
  list(
    pred_draws = pred_draws,
    pred_summary = pred_summary,
    plot = p
  )
}


# Interactions plot function #
make_interaction_plot <- function(
    model_list, # list of 2 models named "Snow_Free" and "Snow"
    data, # df all_data with predictors on original scales
    effect, # focal predictor (to plot on x-axis) - original name of the predictor prior to scaling!
    condition_var, # predictor to condition by - original name of the predictor prior to scaling!
    condition_levels, # condition levels on original scale
    response_label = "Predicted response", # Label for y-axis
    effect_label = effect, # Label for x-axis
    condition_label = condition_var, # Label for legend
    n_points = 100 # how many new data points to use in prediction data
) {
  
  # Original-scale means and sds
  effect_mean <- mean(data[[effect]], na.rm = TRUE)
  effect_sd   <- sd(data[[effect]], na.rm = TRUE)
  
  condition_mean <- mean(data[[condition_var]], na.rm = TRUE)
  condition_sd   <- sd(data[[condition_var]], na.rm = TRUE)
  
  active_days_mean <- mean(data$active_days, na.rm = TRUE)
  active_days_sd   <- sd(data$active_days, na.rm = TRUE)
  
  # Sequence for focal predictor
  effect_vals <- seq(
    min(data[[effect]], na.rm = TRUE),
    max(data[[effect]], na.rm = TRUE),
    length.out = n_points
  )
  
  # Construct names of scaled variables
  z_effect <- paste0("z.", effect)
  z_condition <- paste0("z.", condition_var)
  
  # Prediction grid
  pred_grid <- expand.grid(
    effect_value = effect_vals,
    condition_value = condition_levels,
    active_days = mean(data$active_days, na.rm = TRUE)
  ) |>
    mutate(
      !!effect := effect_value,
      !!condition_var := condition_value,
      
      !!z_effect :=
        (effect_value - effect_mean) / effect_sd,
      
      !!z_condition :=
        (condition_value - condition_mean) / condition_sd,
      
      z.active_days =
        (active_days - active_days_mean) /
        active_days_sd
    ) |>
    select(-effect_value, -condition_value)
  
  # Posterior predictions
  pred_draws <- map2_dfr(
    model_list,
    names(model_list),
    \(mod, season) {
      
      epred_draws(
        mod,
        newdata = pred_grid,
        re_formula = NA
      ) |>
        mutate(
          season = season
        )
    }
  )
  
  # Summaries
  pred_summary <- pred_draws |>
    group_by(
      season,
      .data[[effect]],
      .data[[condition_var]]
    ) |>
    summarise(
      mean = mean(.epred),
      lower = quantile(.epred, 0.025),
      upper = quantile(.epred, 0.975),
      .groups = "drop"
    )
  
  # Plot
  p <- ggplot(
    pred_summary,
    aes(
      x = .data[[effect]],
      y = mean,
      colour = factor(.data[[condition_var]]),
      fill = factor(.data[[condition_var]])
    )
  ) +
    geom_ribbon(
      aes(
        ymin = lower,
        ymax = upper
      ),
      alpha = 0.15,
      colour = NA
    ) +
    geom_line(
      linewidth = 1
    ) +
    facet_wrap(
      ~season,
      ncol = 2
    ) +
    scale_colour_manual(
      values = c(
        "#0072B2",
        "#009E73",
        "#D55E00"
      )
    ) +
    scale_fill_manual(
      values = c(
        "#0072B2",
        "#009E73",
        "#D55E00"
      )
    ) +
    labs(
      x = effect_label,
      y = response_label,
      colour = condition_label,
      fill = condition_label
    ) +
    theme_classic(base_size = 14)
  
  list(
    pred_draws = pred_draws,
    pred_summary = pred_summary,
    plot = p
  )
}



# --------------------------------
# Model 1: Burned binary 
# --------------------------------

## univariate predictor of burned/unburned (categorical)
## random nested intercept in both count and zero-process



### Fit snow-free and snow burned models, then combine in a list (this way they can be re-run separately and summarized together)

Snow_Free <- run_species_model(formula = Woodland.Caribou ~ burned + (1|study_area/site) + offset(z.active_days),
                             df = sf_data,
                             adapt_delta = 0.999
)

Snow <- run_species_model(formula = Woodland.Caribou ~ burned + (1|study_area/site) + offset(z.active_days),
                               df = snow_data,
                               adapt_delta = 0.999
)

## Combine in list and name models
burned_models <- list(Snow_Free, Snow)

names(burned_models) <- c("Snow_Free", "Snow")

names(burned_models)

### Generate and save model diagnostic and predictive check plots
pp_check(burned_models[[1]], type = "dens_overlay")

save_diagnostic_plots(model_list = burned_models,
                      model_type = "burned")

summary(burned_models[[1]])
summary(burned_models[[2]])

### Save a summary of model diagnostics
save_diagnostic_summary(model_list = burned_models,
                        model_type = "burned")

glimpse(as_draws_df(burned_models[[1]]))
### Save a summary of estimates based on posterior draws
save_posterior_summary(parameters = c("b_Intercept",
                                      "b_burned1",
                                      "sd_study_area__Intercept",
                                      "sd_study_area:site__Intercept"),
                       model_list = burned_models,
                       model_type = "burned")



# Generate coefficient draws and summary
burned_coef <- make_coef_summary(burned_models, 
                                 coef = "b_burned1",
                                 term = "burned")

burned_coef$coef_summary
burned_coef$coef_draws



# --------------------------------
# Model 2: Proportion burned 
# --------------------------------

## univariate predictor of proportion burned
## random nested intercept 



### Fit snow-free and snow burned models, then combine in a list (this way they can be re-run separately and summarized together)

Snow_Free <- run_species_model(formula = Woodland.Caribou ~ z.prop_burned + (1|study_area/site) + offset(z.active_days),
                               df = sf_data,
                               adapt_delta = 0.999
)

Snow <- run_species_model(formula = Woodland.Caribou ~ z.prop_burned + (1|study_area/site) + offset(z.active_days),
                          df = snow_data,
                          adapt_delta = 0.999
)

## Combine in list and name models
prop_models <- list(Snow_Free, Snow)

names(prop_models) <- c("Snow_Free", "Snow")

summary(prop_models[[1]])
summary(prop_models[[2]])

### Generate and save model diagnostic and predictive check plots
save_diagnostic_plots(model_list = prop_models,
                      model_type = "prop_burned")

### Save a summary of model diagnostics
save_diagnostic_summary(model_list = prop_models,
                        model_type = "prop_burned")

glimpse(as_draws_df(prop_models[[1]]))
### Save a summary of estimates based on posterior draws
save_posterior_summary(parameters = c("b_Intercept",
                                      "b_z.prop_burned",
                                      "sd_study_area__Intercept",
                                      "sd_study_area:site__Intercept"),
                       model_list = prop_models,
                       model_type = "prop_burned")



# Generate coefficient draws and summary
prop_coef <- make_coef_summary(prop_models, 
                                 coef = "b_z.prop_burned",
                                 term = "prop_burned")

prop_coef$coef_summary
prop_coef$coef_draws

# ---------------------------------------------------
# Model 3: Proportion burned * Quadratic burn age 
# ---------------------------------------------------

### Fit snow-free and snow burned models, then combine in a list (this way they can be re-run separately and summarized together)

Snow_Free <- run_species_model(formula = Woodland.Caribou ~ z.prop_burned*z.burn_age + z.prop_burned*I(z.burn_age^2) + (1|study_area/site) + offset(z.active_days),
                               df = sf_data,
                               adapt_delta = 0.999
)

Snow <- run_species_model(formula = Woodland.Caribou ~ z.prop_burned*z.burn_age + z.prop_burned*I(z.burn_age^2) + (1|study_area/site) + offset(z.active_days),
                          df = snow_data,
                          adapt_delta = 0.999
)

## Combine in list and name models
prop_quad_models <- list(Snow_Free, Snow)

names(prop_quad_models) <- c("Snow_Free", "Snow")

### Generate and save model diagnostic and predictive check plots
save_diagnostic_plots(model_list = prop_quad_models,
                      model_type = "prop_quadage")

### Save a summary of model diagnostics
save_diagnostic_summary(model_list = prop_quad_models,
                        model_type = "prop_quadage")

glimpse(as_draws_df(prop_quad_models[[1]]))
### Save a summary of estimates based on posterior draws
save_posterior_summary(parameters = c("b_Intercept",
                                      "b_z.prop_burned",
                                      "b_z.burn_age",
                                      "b_Iz.burn_ageE2",
                                      "b_z.prop_burned:z.burn_age",
                                      "b_z.prop_burned:Iz.burn_ageE2",
                                      "sd_study_area__Intercept",
                                      "sd_study_area:site__Intercept"),
                       model_list = prop_quad_models,
                       model_type = "prop_quadage")



# Generate coefficient draws and summary
prop_quadage_coef <- make_coef_summary(prop_quad_models, 
                               coef = c("b_z.prop_burned",
                                        "b_z.burn_age",
                                        "b_Iz.burn_ageE2",
                                        "b_z.prop_burned:z.burn_age",
                                        "b_z.prop_burned:Iz.burn_ageE2"),
                               term = c("prop_burned",
                                        "burn_age",
                                        "burn_ageE2",
                                        "prop_burned:burn_age",
                                        "prop_burned:burn_ageE2"))

prop_quadage_coef$coef_summary
prop_quadage_coef$coef_draws

# ---------------------------------------------------
# Model 4: Proportion burned * Burn severity 
# ---------------------------------------------------

Snow_Free <- run_species_model(formula = Woodland.Caribou ~ z.prop_burned*z.mean_severity + (1|study_area/site) + offset(z.active_days),
                               df = sf_data,
                               adapt_delta = 0.999
)

Snow <- run_species_model(formula = Woodland.Caribou ~ z.prop_burned*z.mean_severity + (1|study_area/site) + offset(z.active_days),
                          df = snow_data,
                          adapt_delta = 0.999
)

## Combine in list and name models
prop_sev_models <- list(Snow_Free, Snow)

names(prop_sev_models) <- c("Snow_Free", "Snow")

### Generate and save model diagnostic and predictive check plots
save_diagnostic_plots(model_list = prop_sev_models,
                      model_type = "prop_severity")

### Save a summary of model diagnostics
save_diagnostic_summary(model_list = prop_sev_models,
                        model_type = "prop_severity")

glimpse(as_draws_df(prop_sev_models[[1]]))
### Save a summary of estimates based on posterior draws
save_posterior_summary(parameters = c("b_Intercept",
                                      "b_z.prop_burned",
                                      "b_z.mean_severity",
                                      "b_z.prop_burned:z.mean_severity",
                                      "sd_study_area__Intercept",
                                      "sd_study_area:site__Intercept"),
                       model_list = prop_sev_models,
                       model_type = "prop_severity")



# Generate coefficient draws and summary
prop_sev_coef <- make_coef_summary(prop_sev_models, 
                                       coef = c("b_z.prop_burned",
                                                "b_z.mean_severity",
                                                "b_z.prop_burned:z.mean_severity"),
                                       term = c("prop_burned",
                                                "mean_severity",
                                                "prop_burned:mean_severity"))
#-------------------------------------
# Coefficient plots, faceted by model
#-------------------------------------


## Combine all coefficient draws and summaries 
coef_draws <- bind_rows(
  burned_coef$coef_draws       |> mutate(model = "Burned (binary)"),
  prop_coef$coef_draws         |> mutate(model = "Burned (proportion)"),
  prop_sev_coef$coef_draws     |> mutate(model = "Proportion*Severity"),
  prop_quadage_coef$coef_draws |> mutate(model = "Proportion*QuadAg")
)

coef_summary <- bind_rows(
  burned_coef$coef_summary       |> mutate(model = "Burned (binary)"),
  prop_coef$coef_summary         |> mutate(model = "Burned (proportion)"),
  prop_sev_coef$coef_summary     |> mutate(model = "Proportion*Severity"),
  prop_quadage_coef$coef_summary |> mutate(model = "Proportion*QuadAge")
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


## All models together
coef_plot <- make_coefficient_plot(coef_summary)
win.graph()
coef_plot

### Save plot
ggsave(
  "figures/Caribou_models/All_model_coef_posterior_estimates.png",
  coef_plot,
  width = 8,
  height = 12,
  dpi = 300
)

## Hypothesis testing - what's the probability of the posterior being above/below zero?
save_hyp_test(burned_coef, "burned")
save_hyp_test(prop_coef, "prop_burned")
save_hyp_test(prop_quadage_coef, "propburned_quadage")
save_hyp_test(prop_sev_coef, "prop_burned_severity")

#---------------------------
# Examining interactions
#---------------------------

#### Prop_burned * burn severity ####

prop_sev_ce1 <- make_interaction_plot(model_list = prop_sev_models,
                                      data = occ_data,
                                      effect = "prop_burned",
                                      condition_var = "mean_severity",
                                      condition_levels = c(0, 0.5, 1),
                                      effect_label = "Proportion burned",
                                      response_label = "Predicted caribou detections",
                                      condition_label = "Mean fire severity"
)
win.graph()
prop_sev_ce1$plot

## Save severity interaction plot
ggsave(
  "figures/Caribou_models/propburned_severity_interaction_plots.png",
  prop_sev_ce1$plot,
  width = 12,
  height = 8,
  dpi = 300
)

### Model 8: quadratic age model with prop_burned interaction
# plot the z.prop_burned * Iz.burn_ageE2 interaction

prop_quad_age_ce1 <- make_interaction_plot(
  model_list = prop_quad_models,
  data = all_data,
  effect = "prop_burned",
  condition_var = "burn_age",
  condition_levels = c(5, 25, 45),
  effect_label = "Proportion burned",
  response_label = "Predicted moose detections",
  condition_label = "Burn age"
)

win.graph()
prop_quad_age_ce1$plot


## Save severity interaction plot
ggsave(
  "figures/Caribou_models/propburned_quadage_interaction_plots.png",
  prop_quad_age_ce1$plot,
  width = 12,
  height = 8,
  dpi = 300
)

### Still need to make a conditional effects plot for prop_burned