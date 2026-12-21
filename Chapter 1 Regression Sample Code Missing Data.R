# =============================================================================
# Ordinal Regression Analyses with Missing Data
#
# Purpose:
#   Estimate ordinal regression models examining the association between
#   region of interest volumes and spatial reorientation strategies in imputed datasets.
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

# Data Prep, Blimp --------------------------------------------------------
# Imputed Datasets were generated using Blimp version 3.2.3, 50 datasets w/ 
# 100,000 imputations. All imputations converged

Geo_Blimp_dat <- read.csv("Geo Probit Data*.csv")
Landmark_Blimp_dat <- read.csv("Landmark Probit Data*.csv")

# Z-scoring variables used in analyses
z_vars <- c("Age_Months", "Parent_Ed_Cont", "T1_Seconds", "Whole_Brain_Vol", "LA_Vol", "RA_Vol", "LP_Vol",
            "RP_Vol", "Left_PHG_Vol", "Right_PHG_Vol", "Left_RSC_Vol", "Right_RSC_Vol")

Geo_Blimp_dat_z <- Geo_Blimp_dat %>%
  group_by(.imp) %>%
  mutate(across(all_of(z_vars),
                ~ as.numeric(scale(.)),
                .names = "{.col}_scaled")) %>%
  ungroup()

# Re-scaling geometric strategy to ordinal factor w/ 4 levels, can provide script 
# checking assumptions for different levels of ordinal variable if necessary.

Geo_Blimp_dat_z$Geometric_Strategy_Four_Levels <- factor(
  ifelse(Geo_Blimp_dat_z$Geometric_Strategy %in% c(3, 4, 5), 5, 
         Geo_Blimp_dat_z$Geometric_Strategy),
  ordered = TRUE
)

str(Geo_Blimp_dat_z$Geometric_Strategy_Four_Levels) 

Geo_Blimp_dat_z$Child_Gender <- factor(Geo_Blimp_dat_z$Child_Gender, levels = c(0,1))

Geo_imp_list <- split(Geo_Blimp_dat_z, Geo_Blimp_dat_z$.imp)

Landmark_Blimp_dat_z <- Landmark_Blimp_dat %>%
  group_by(.imp) %>%
  mutate(across(all_of(z_vars),
                ~ as.numeric(scale(.)),
                .names = "{.col}_scaled")) %>%
  ungroup()

# # Re-scaling featural strategy to ordinal factor w/ 5 levels, can provide 
# script checking assumptions for different levels of ordinal variable if necessary. 
Landmark_Blimp_dat_z$Featural_Strategy_5_Levels <- factor(
  ifelse(Landmark_Blimp_dat_z$Featural_Strategy %in% c(2, 3), 3,
         ifelse(Landmark_Blimp_dat_z$Featural_Strategy %in% c(7, 8), 8,
                Landmark_Blimp_dat_z$Featural_Strategy)),
  ordered = TRUE
)

Landmark_Blimp_dat_z$Child_Gender <- factor(Landmark_Blimp_dat_z$Child_Gender, levels = c(0,1))

Landmark_imp_list <- split(Landmark_Blimp_dat_z, Landmark_Blimp_dat_z$.imp)

# Load Function ----------------------------------------------------------
# Fits ordinal regression models, pools w/ Rubin's Rules, and can be used to make tables
fit_polr_model_imputed <- function(model_list,
                                   pooled_result,
                                   predictor_name) {
  
  # pooled coefficient table (from mitml)
  tbl <- as.data.frame(pooled_result$estimates)
  tbl$Term <- rownames(tbl)
  rownames(tbl) <- NULL
  
  # remove thresholds
  tbl <- tbl[!grepl("\\|", tbl$Term), ]
  
  # rename to match LISTWISE format EXACTLY
  names(tbl)[names(tbl) == "Estimate"]   <- "Value"
  names(tbl)[names(tbl) == "Std.Error"]  <- "Std. Error"
  names(tbl)[names(tbl) == "t.value"]    <- "t value"
  
  # p-value (same logic as listwise, but column already exists sometimes)
  if (!"p value" %in% names(tbl)) {
    tbl$`p value` <- 2 * pnorm(abs(tbl$`t value`), lower.tail = FALSE)
  }
  
  # CI (Rubin pooled SE already used, so normal approx is correct here)
  crit <- 1.96
  
  tbl$`CI lower` <- tbl$Value - crit * tbl$`Std. Error`
  tbl$`CI upper` <- tbl$Value + crit * tbl$`Std. Error`
  
  # rounding (identical to listwise function)
  tbl$Value <- round(tbl$Value, 2)
  tbl$`Std. Error` <- round(tbl$`Std. Error`, 2)
  tbl$`t value` <- round(tbl$`t value`, 2)
  tbl$`p value` <- round(tbl$`p value`, 3)
  tbl$`CI lower` <- round(tbl$`CI lower`, 2)
  tbl$`CI upper` <- round(tbl$`CI upper`, 2)
  
  tbl$`95% CI` <- paste0("[", tbl$`CI lower`, ", ", tbl$`CI upper`, "]")
  
  tbl$`CI lower` <- NULL
  tbl$`CI upper` <- NULL
  
  tbl <- tbl[, c("Term", "Value", "Std. Error", "t value", "p value", "95% CI")]
  
  list(
    model = pooled_result,
    predictor = predictor_name,
    summary = NULL,
    table = tbl
  )
}

# Running Imputed Models ------------------------------------------------------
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

# Geometric Strategy Models
Geo_Models_imp <- lapply(names(ROIs), function(region) {
  
  predictor <- ROIs[[region]]
  
  models <- lapply(Geo_imp_list, function(df) {
    polr(
      Geometric_Strategy_Four_Levels ~
        get(predictor) +
        Age_Months_scaled +
        T1_Seconds_scaled +
        Whole_Brain_Vol_scaled +
        Child_Gender +
        Parent_Ed_Cont_scaled,
      data = df,
      method = "probit",
      Hess = TRUE
    )
  })
  
  mitml_list <- as.mitml.result(models)
  pooled <- testEstimates(mitml_list, extra.pairs = TRUE)
  
  fit_polr_model_imputed(models, pooled, predictor)
})

names(Geo_Models_imp) <- names(ROIs)
# Using Right PHG as an example of how to call the table for a specific model. Comment out to run.
# Geo_Models_imp$`Right PHG`$table

# Featural Strategy Models
Feat_Models_imp <- lapply(names(ROIs), function(region) {
  
  predictor <- ROIs[[region]]
  
  models <- lapply(Landmark_imp_list, function(df) {
    polr(
      Featural_Strategy_5_Levels ~
        get(predictor) +
        Age_Months_scaled +
        T1_Seconds_scaled +
        Whole_Brain_Vol_scaled +
        Child_Gender +
        Parent_Ed_Cont_scaled,
      data = df,
      method = "probit",
      Hess = TRUE
    )
  })
  
  mitml_list <- as.mitml.result(models)
  pooled <- testEstimates(mitml_list, extra.pairs = TRUE)
  
  fit_polr_model_imputed(models, pooled, predictor)
})

names(Feat_Models_imp) <- names(ROIs)
# Using Right RSC as an example of how to call the table for a specific model. Comment out to run.
# Feat_Models_imp$`Right RSC`$table

# Make Forest Plot --------------------------------------------------------
# Simple way to visually display results for both strategies

# Function for extracting information for forest plot 
extract_imputed_polr_table <- function(model_obj, model_name, figure_label) {
  
  model <- model_obj$model
  
  S <- as.data.frame(model$estimates)
  S$Predictor <- rownames(S)
  rownames(S) <- NULL
  
  # remove thresholds
  S <- S[!grepl("\\|", S$Predictor), ]
  
  # FIX: clean "get(predictor)" artifact
  S$Predictor <- gsub("^get\\(predictor\\)$", model_obj$predictor, S$Predictor)
  
  # standardize column names
  S <- dplyr::rename(
    S,
    Estimate = Estimate,
    Std.Error = Std.Error,
    t.value = t.value
  )
  
  # CI using Rubin SE
  S$CI_low  <- S$Estimate - 1.96 * S$Std.Error
  S$CI_high <- S$Estimate + 1.96 * S$Std.Error
  
  # p-values
  S$p_value <- 2 * pnorm(abs(S$t.value), lower.tail = FALSE)
  
  S$Model <- model_name
  S$Figure <- figure_label
  
  return(S)
}

roi_terms <- c(
  "LA_Vol_scaled", "RA_Vol_scaled",
  "LP_Vol_scaled", "RP_Vol_scaled",
  "Left_PHG_Vol_scaled", "Right_PHG_Vol_scaled",
  "Left_RSC_Vol_scaled", "Right_RSC_Vol_scaled"
)

Geo_imputed_dat <- bind_rows(lapply(names(Geo_Models_imp), function(region) {
  extract_imputed_polr_table(
    Geo_Models_imp[[region]],
    model_name = region,
    figure_label = "Geometric Strategy"
  )
}))

Feat_imputed_dat <- bind_rows(lapply(names(Feat_Models_imp), function(region) {
  extract_imputed_polr_table(
    Feat_Models_imp[[region]],
    model_name = region,
    figure_label = "Featural Strategy"
  )
}))

# Combined datasets together for plot
forest_dat <- bind_rows(Geo_imputed_dat, Feat_imputed_dat)

forest_dat <- forest_dat %>%
  filter(Predictor %in% roi_terms)

forest_dat <- forest_dat %>%
  mutate(
    Sig = ifelse(p_value <= 0.05, "Significant", "NS"),
    Lower_CI = CI_low,
    Upper_CI = CI_high
  )

ggplot(forest_dat, aes(x = Estimate, y = Model, color = Sig)) +
  
  geom_point(size = 3) +
  
  geom_errorbarh(
    aes(xmin = Lower_CI, xmax = Upper_CI),
    height = 0.2,
    linewidth = 1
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
    color = "Significance"
  ) +
  
  theme_minimal(base_size = 14, base_family = "Times") +
  
  theme(
    legend.position = "top",
    panel.spacing = unit(1, "lines"),
    strip.text = element_text(size = 16, face = "bold")
  )


