# =============================================================================
# Ordinal Regression Analysis
#
# Purpose:
#   Estimate ordinal regression models examining the association between
#   region of interest volumes and spatial reorientation strategies in both
#   listwise and imputed datasets.
#
# Author: Nick Mattox

# Last Updated 7/25/26
# =============================================================================

library(MASS)
library(brant)
library(dplyr)
library(tidyr)
library(mitml)
library(mice)
library(purrr)
library(ggplot2)
library(DescTools)
library(stringr)
library(tibble)

# Data Prep, Listwise ---------------------------------------------------------------
# Loading in original dataset
Original_dat <- read.csv("Probit Dataset Original.csv")

# Subsetting out missing data, interested in kids with complete reorientation trials and usable T1 w/ manual segmentation 
Listwise_dat <- subset(Original_dat, Reorientation_Total_Trials == 8 &
                         !is.na(Whole_Brain_Vol) & !is.na(LA_Vol))

# Scaling variables
Listwise_dat$Age_scaled <- scale(Listwise_dat$Age_Months)
Listwise_dat$Ed_scaled <- scale(Listwise_dat$Parent_Ed_Cont)
Listwise_dat$Seconds_scaled <- scale(Listwise_dat$T1_Seconds)
Listwise_dat$Whole_Brain_Vol_scaled <- scale(Listwise_dat$Whole_Brain_Vol)
Listwise_dat$LA_Vol_scaled <- scale(Listwise_dat$LA_Vol)
Listwise_dat$RA_Vol_scaled <- scale(Listwise_dat$RA_Vol)
Listwise_dat$LP_Vol_scaled <- scale(Listwise_dat$LP_Vol)
Listwise_dat$RP_Vol_scaled <- scale(Listwise_dat$RP_Vol)
Listwise_dat$Left_RSC_Vol_scaled <- scale(Listwise_dat$Left_RSC_Vol)
Listwise_dat$Right_RSC_Vol_scaled <- scale(Listwise_dat$Right_RSC_Vol)
Listwise_dat$Left_PHG_Vol_scaled <- scale(Listwise_dat$Left_PHG_Vol)
Listwise_dat$Right_PHG_Vol_scaled <- scale(Listwise_dat$Right_PHG_Vol)


# Converting strategy variables and sex to factors
Listwise_dat$Geometric_Strategy_ord <- factor(Listwise_dat$Geometric_Strategy,
                                              ordered = TRUE)

str(Listwise_dat$Geometric_Strategy_ord) # ordinal factor w/ 6 levels

# Re-scaling geometric strategy to ordinal factor w/ 4 levels, can provide script checking assumptions for different levels of ordinal variable if necessary

Listwise_dat$Geometric_Strategy_Four_Levels <- factor(
  ifelse(Listwise_dat$Geometric_Strategy %in% c(3, 4, 5), 5, 
         Listwise_dat$Geometric_Strategy),
  ordered = TRUE
)

str(Listwise_dat$Geometric_Strategy_Four_Levels) # ordinal factor w/ 4 levels

Listwise_dat$Featural_Strategy_ord <- factor(Listwise_dat$Featural_Strategy,
                                             ordered = TRUE)

str(Listwise_dat$Featural_Strategy) # ordinal factor w/ 7 levels

# Re-scaling featural strategy to ordinal factor w/ 5 levels, can provide script checking assumptions for different levels of ordinal variable if necessary

# Rescaling featural Strategy to 5 levels 
Listwise_dat$Featural_Strategy_5_Levels <- factor(
  ifelse(Listwise_dat$Featural_Strategy %in% c(2, 3), 3,
         ifelse(Listwise_dat$Featural_Strategy %in% c(7, 8), 8,
                Listwise_dat$Featural_Strategy)),
  ordered = TRUE
)

str(Listwise_dat$Featural_Strategy_5_Levels) # ordinal factor w/ 5 levels

Listwise_dat$Child_Gender <- factor(Listwise_dat$Child_Gender, levels = c(0,1))

str(Listwise_dat$Child_Gender)

# Listwise Models Functions ------------------------------------------------
# Function for making tables for listwise data
get_polr_table <- function(model,
                           digits_coef = 2,
                           digits_p = 3,
                           conf_level = 0.95) {
  
  # Extract coefficient table
  S <- as.data.frame(coef(summary(model)))
  S$Term <- rownames(S)
  rownames(S) <- NULL
  
  # Remove threshold (cutpoint) parameters
  S <- S[!grepl("\\|", S$Term), ]
  
  # Calculate two-sided p-values
  S$`p value` <- 2 * pnorm(abs(S$`t value`), lower.tail = FALSE)
  
  # Confidence intervals
  ci <- as.data.frame(confint.default(model, level = conf_level))
  ci$Term <- rownames(ci)
  rownames(ci) <- NULL
  names(ci)[1:2] <- c("CI lower", "CI upper")
  
  # Merge coefficients with confidence intervals
  tbl <- merge(
    S,
    ci,
    by = "Term",
    all.x = TRUE,
    sort = FALSE
  )
  
  # Round values
  tbl$Value <- round(tbl$Value, digits_coef)
  tbl$`Std. Error` <- round(tbl$`Std. Error`, digits_coef)
  tbl$`t value` <- round(tbl$`t value`, digits_coef)
  tbl$`p value` <- round(tbl$`p value`, digits_p)
  tbl$`CI lower` <- round(tbl$`CI lower`, digits_coef)
  tbl$`CI upper` <- round(tbl$`CI upper`, digits_coef)
  
  # Combine confidence intervals into one column
  tbl$`95% CI` <- paste0(
    "[",
    tbl$`CI lower`,
    ", ",
    tbl$`CI upper`,
    "]"
  )
  
  # Remove separate CI columns
  tbl$`CI lower` <- NULL
  tbl$`CI upper` <- NULL
  
  # Reorder columns
  tbl <- tbl[, c(
    "Term",
    "Value",
    "Std. Error",
    "t value",
    "p value",
    "95% CI"
  )]
  
  return(tbl)
}

# Runs probit regression models w/ consistent covariates across specified predictors
fit_polr_model <- function(outcome,
                           predictor,
                           data,
                           covariates = c(
                             "Age_scaled",
                             "Seconds_scaled",
                             "Whole_Brain_Vol_scaled",
                             "Child_Gender",
                             "Ed_scaled"
                           ),
                           method = "probit") {
  
  predictors <- c(predictor, covariates)
  
  formula <- as.formula(
    paste(outcome, "~", paste(predictors, collapse = " + "))
  )
  
  model <- MASS::polr(
    formula,
    data = data,
    method = method,
    Hess = TRUE
  )
  
  list(
    model = model,
    predictor = predictor,
    summary = summary(model),
    table = get_polr_table(model)
  )
  
}

# Fitting Listwise Models -----------------------------------------------------
# Specify regions of interest (ROIs)
ROIs <- c(
  
  "Left Anterior Hippocampus" = "LA_Vol_scaled",
  
  "Right Anterior Hippocampus" = "RA_Vol_scaled",
  
  "Left Posterior Hippocampus" = "LP_Vol_scaled",
  
  "Right Posterior Hippocampus" = "RP_Vol_scaled",
  
  "Left PHG" = "Left_PHG_Vol_scaled",
  
  "Right PHG" = "Right_PHG_Vol_scaled",
  
  "Left RSC" = "Left_RSC_Vol_scaled",
  
  "Right RSC" = "Right_RSC_Vol_scaled"
  
)

# Run all models predicting geometric strategy scores w/ a different ROI as the 
# focal predictor.
Geo_Models <- lapply(names(ROIs), function(region) {
  
  fit_polr_model(
    outcome = "Geometric_Strategy_Four_Levels",
    predictor = ROIs[[region]],
    data = Listwise_dat
  )
})

names(Geo_Models) <- names(ROIs)

# Run all models predicting featural strategy scores w/ a different ROI as the 
# focal predictor.
Featural_Models <- lapply(names(ROIs), function(region) {
  
  fit_polr_model(
    outcome = "Featural_Strategy_5_Levels",
    predictor = ROIs[[region]],
    data = Listwise_dat
  )
})

names(Featural_Models) <- names(ROIs)

# Functions for Plotting Listwise Models ------------------------------------------------
predict_polr_grid <- function(model_obj,
                              data,
                              covariate_values = NULL,
                              n = 101) {
  
  model <- model_obj$model
  predictor <- model_obj$predictor
  
  # -------------------------
  # outcome levels (CRITICAL FIX)
  # -------------------------
  outcome_levels <- levels(model$model[[1]])
  
  # -------------------------
  # grid
  # -------------------------
  xgrid <- seq(
    min(data[[predictor]], na.rm = TRUE),
    max(data[[predictor]], na.rm = TRUE),
    length.out = n
  )
  
  coefs <- coef(model)
  thresholds <- model$zeta
  
  if (is.null(covariate_values)) {
    covariate_values <- c(
      Age_scaled = 0,
      Seconds_scaled = 0,
      Whole_Brain_Vol_scaled = 0,
      Child_Gender1 = 0,
      Ed_scaled = 0
    )
  }
  
  eta <- as.numeric(coefs[predictor]) * xgrid
  
  for (nm in names(covariate_values)) {
    if (nm %in% names(coefs)) {
      eta <- eta + as.numeric(coefs[nm]) * covariate_values[[nm]]
    }
  }
  
  cum_probs <- sapply(thresholds, function(th) pnorm(th - eta))
  
  K <- ncol(cum_probs) + 1
  
  pred <- matrix(NA_real_, nrow = length(xgrid), ncol = K)
  
  pred[,1] <- cum_probs[,1]
  
  if (K > 2) {
    for (k in 2:(K - 1)) {
      pred[,k] <- cum_probs[,k] - cum_probs[,k - 1]
    }
  }
  
  pred[,K] <- 1 - cum_probs[,ncol(cum_probs)]
  
  # assign correct labels dynamically
  colnames(pred) <- outcome_levels
  
  df_long <- data.frame(
    x = rep(xgrid, times = K),
    category = rep(outcome_levels, each = length(xgrid)),
    prob = as.vector(pred)
  )
  
  df_long$category <- factor(df_long$category, levels = outcome_levels)
  df_long <- df_long[is.finite(df_long$prob), ]
  
  list(
    data = df_long,
    predictor = "x",
    outcome_levels = outcome_levels
  )
}

plot_polr_prediction <- function(pred_obj,
                                 title,
                                 predictor_label,
                                 colors,
                                 y_limits = c(0, 0.75)) {
  
  ggplot(pred_obj$data,
         aes(x = x, y = prob, color = category, group = category)) +
    
    geom_line(linewidth = 1.2) +
    
    labs(
      title = title,
      x = predictor_label,
      y = "Predicted probability",
      color = "Strategy Scores"
    ) +
    
    scale_color_manual(
      values = colors,
      drop = FALSE,
      na.translate = FALSE
    ) +
    
    scale_y_continuous(
      limits = y_limits,
      breaks = seq(0, y_limits[2], by = 0.1),
      oob = scales::squish
    ) +
    
    theme_minimal(base_family = "Times New Roman") +
    theme(
      text = element_text(size = 18),
      axis.title = element_text(size = 18),
      axis.text = element_text(size = 16),
      legend.title = element_text(size = 16),
      legend.text = element_text(size = 14),
      plot.title = element_text(size = 20, hjust = 0.5),
      panel.grid = element_blank()
    )
}

# Plotting Outputs --------------------------------------------------------
Geo_colors <- c(
  "5" = "#66CC99",
  "6" = "#33CCFF",
  "7" = "#FF9900",
  "8" = "#CC99CC"
)

Geo_pred_list <- lapply(names(Geo_Models), function(region) {
  
  predict_polr_grid(
    Geo_Models[[region]],
    data = Listwise_dat
  )
})

names(Geo_pred_list) <- names(Geo_Models)

plots_geo <- lapply(names(Geo_pred_list), function(region) {
  
  plot_polr_prediction(
    pred_obj = Geo_pred_list[[region]],
    title = region,
    predictor_label = ROIs[[region]],
    colors = Geo_colors
  )
})

names(plots_geo) <- names(Geo_pred_list)

Featural_colors <- c(
  "3" = "#CCCC33",
  "4" = "#FF3366",
  "5" = "#66CC99",
  "6" = "#33CCFF",
  "8" = "#CC99CC"  
)

Featural_pred_list <- lapply(names(Featural_Models), function(region) {
  
  predict_polr_grid(
    Featural_Models[[region]],
    data = Listwise_dat
  )
})

names(Featural_pred_list) <- names(Featural_Models)

plots_featural <- lapply(names(Featural_pred_list), function(region) {
  
  plot_polr_prediction(
    pred_obj = Featural_pred_list[[region]],
    title = region,
    predictor_label = ROIs[[region]],
    colors = Featural_colors
  )
})

names(plots_featural) <- names(Featural_pred_list)


# Forest Plot ------------------------------------------------------------
extract_polr_table <- function(model_obj, model_name, figure_label) {
  
  model <- model_obj$model
  
  S <- as.data.frame(coef(summary(model)))
  S$Predictor <- rownames(S)
  rownames(S) <- NULL
  
  # remove thresholds
  S <- S[!grepl("\\|", S$Predictor), ]
  
  # standardize names safely
  S <- dplyr::rename(
    S,
    Estimate = Value,
    Std.Error = `Std. Error`
  )
  
  # CI from model
  ci <- as.data.frame(confint.default(model))
  ci$Predictor <- rownames(ci)
  rownames(ci) <- NULL
  names(ci)[1:2] <- c("CI_low", "CI_high")
  
  out <- merge(S, ci, by = "Predictor", all.x = TRUE)
  
  out$Model <- model_name
  out$Figure <- figure_label
  
  # CRITICAL FIX: compute z directly (NO t value)
  out$z <- out$Estimate / out$Std.Error
  out$p_value <- 2 * pnorm(abs(out$z), lower.tail = FALSE)
  
  return(out)
}
Geo_models <- bind_rows(lapply(names(Geo_Models), function(region) {
  extract_polr_table(
    Geo_Models[[region]],
    model_name = region,
    figure_label = "Geometric Strategy"
  )
}))

Featural_models <- bind_rows(lapply(names(Featural_Models), function(region) {
  extract_polr_table(
    Featural_Models[[region]],
    model_name = region,
    figure_label = "Featural Strategy"
  )
}))

forest_dat <- bind_rows(Geo_models, Featural_models)

forest_dat <- forest_dat %>%
  mutate(
    Lower_CI = ifelse(is.na(CI_low), Estimate - 1.96 * Std.Error, CI_low),
    Upper_CI = ifelse(is.na(CI_high), Estimate + 1.96 * Std.Error, CI_high)
  )

forest_dat <- forest_dat %>%
  mutate(
    p_value = 2 * pnorm(abs(`t value`), lower.tail = FALSE),
    Sig = ifelse(p_value <= 0.05, "Significant", "NS")
  )

roi_terms <- c(
  "LA_Vol_scaled", "RA_Vol_scaled",
  "LP_Vol_scaled", "RP_Vol_scaled",
  "Left_PHG_Vol_scaled", "Right_PHG_Vol_scaled",
  "Left_RSC_Vol_scaled", "Right_RSC_Vol_scaled"
)

forest_dat <- forest_dat %>%
  filter(Predictor %in% roi_terms)

ggplot(forest_dat, aes(x = Estimate, y = Model, color = Sig)) +
  
  geom_point(size = 3) +
  
  geom_errorbarh(
    aes(xmin = Lower_CI, xmax = Upper_CI),
    height = 0.2
  ) +
  
  geom_vline(xintercept = 0, linetype = "dashed", color = "black") +
  
  facet_wrap(~ Figure, scales = "free_y") +
  
  scale_color_manual(values = c(
    "Significant" = "firebrick",
    "NS" = "gray60"
  )) +
  
  labs(
    x = "Ordinal Probit Estimate",
    y = "Model",
    title = "Forest Plot of Ordinal Regression Effects",
    color = "Significance:"
  ) +
  
  theme_minimal(base_size = 14, base_family = "Times") +
  
  theme(
    legend.position = "top",
    panel.spacing = unit(1, "lines"),
    strip.text = element_text(size = 16, face = "bold")
  )