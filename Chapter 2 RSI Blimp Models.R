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
library(car)
library(pscl)

# Load function for pooling w/ diagnostic info
get_pooled_results <- function(pooled_object,
                               model_list = NULL,
                               data_list = NULL,
                               pooled_diagnostics = NULL,
                               compute_diagnostics = TRUE,
                               digits_coef = 2,
                               digits_p = 3,
                               conf_level = 0.95) {
  
  # =========================================================
  # PART 1: Compute pooled diagnostics if requested
  # =========================================================
  if (compute_diagnostics && is.null(pooled_diagnostics)) {
    
    if (is.null(model_list) || is.null(data_list)) {
      stop("If compute_diagnostics = TRUE, you must supply model_list and data_list.")
    }
    
    results <- mapply(function(mod, dat) {
      
      # --- Extract response variable ---
      response_var <- all.vars(formula(mod))[1]
      
      # --- Fit null model (intercept only) ---
      null_formula <- as.formula(paste(response_var, "~ 1"))
      null_mod <- MASS::polr(null_formula, data = dat, method = "probit", Hess = TRUE)
      
      # --- Log-likelihoods ---
      LL_full <- as.numeric(logLik(mod))
      LL_null <- as.numeric(logLik(null_mod))
      
      # --- Pseudo-R²s ---
      R2_vals <- tryCatch({
        r2 <- DescTools::PseudoR2(mod, which = c("McFadden", "CoxSnell", "Nagelkerke"))
        
        # Force to numeric vector
        r2 <- as.numeric(r2)
        
        # Safety: ensure length 3
        if (length(r2) != 3) {
          c(NA_real_, NA_real_, NA_real_)
        } else {
          r2
        }
      }, error = function(e) {
        c(NA_real_, NA_real_, NA_real_)
      })
      
      
      # Safety check
      if (length(R2_vals) != 3) {
        R2_vals <- c(NA_real_, NA_real_, NA_real_)
      }
      
      # --- Likelihood ratio test ---
      LR <- 2 * (LL_full - LL_null)
      df_diff <- attr(logLik(mod), "df") - attr(logLik(null_mod), "df")
      p_val <- pchisq(LR, df = df_diff, lower.tail = FALSE)
      
      # --- VIFs ---
      VIF_vals <- tryCatch({
        car::vif(mod)
      }, error = function(e) NA)
      
      # --- AIC / BIC ---
      AIC_val <- AIC(mod)
      BIC_val <- BIC(mod)
      
      list(
        LL_full = LL_full,
        LL_null = LL_null,
        LR = LR,
        LR_p = p_val,
        McFadden   = R2_vals[1],
        CoxSnell   = R2_vals[2],
        Nagelkerke = R2_vals[3],
        VIF = VIF_vals,
        AIC = AIC_val,
        BIC = BIC_val
      )
      
    }, model_list, data_list, SIMPLIFY = FALSE)
    
    # --- Combine numeric results ---
    num_results <- do.call(rbind, lapply(results, function(x) {
      data.frame(
        LL_full = x$LL_full,
        LL_null = x$LL_null,
        LR = x$LR,
        LR_p = x$LR_p,
        McFadden = x$McFadden,
        CoxSnell = x$CoxSnell,
        Nagelkerke = x$Nagelkerke,
        AIC = x$AIC,
        BIC = x$BIC
      )
    }))
    
    # --- Pool numeric results ---
    pooled_summary <- data.frame(
      LL_full_mean = mean(num_results$LL_full, na.rm = TRUE),
      LL_null_mean = mean(num_results$LL_null, na.rm = TRUE),
      LR_mean = mean(num_results$LR, na.rm = TRUE),
      LR_p_mean = mean(num_results$LR_p, na.rm = TRUE),
      McFadden_mean = mean(num_results$McFadden, na.rm = TRUE),
      CoxSnell_mean = mean(num_results$CoxSnell, na.rm = TRUE),
      Nagelkerke_mean = mean(num_results$Nagelkerke, na.rm = TRUE),
      AIC_mean = mean(num_results$AIC, na.rm = TRUE),
      BIC_mean = mean(num_results$BIC, na.rm = TRUE)
    )
    
    # --- Pool VIFs ---
    all_vifs <- tryCatch({
      do.call(cbind, lapply(results, function(x) x$VIF))
    }, error = function(e) NULL)
    
    pooled_vifs <- if (!is.null(all_vifs)) {
      rowMeans(all_vifs, na.rm = TRUE)
    } else {
      NA
    }
    
    pooled_diagnostics <- list(
      pooled_fit = pooled_summary,
      pooled_vif = pooled_vifs,
      all_imputations = num_results
    )
  }
  
  # =========================================================
  # PART 2: Build coefficient table
  # =========================================================
  pooled_tbl <- as.data.frame(pooled_object$estimates)
  
  # --- Confidence intervals ---
  alpha <- 1 - conf_level
  crit <- qt(1 - alpha / 2, df = pooled_tbl[, "df"])
  
  pooled_tbl$CI.lower <- pooled_tbl$Estimate - crit * pooled_tbl$Std.Error
  pooled_tbl$CI.upper <- pooled_tbl$Estimate + crit * pooled_tbl$Std.Error
  
  ci_label <- paste0(conf_level * 100, "% CI")
  pooled_tbl[[ci_label]] <- paste0(
    "[",
    round(pooled_tbl$CI.lower, digits_coef), ", ",
    round(pooled_tbl$CI.upper, digits_coef), "]"
  )
  
  # --- Rounding ---
  pooled_tbl$Estimate  <- round(pooled_tbl$Estimate, digits_coef)
  pooled_tbl$Std.Error <- round(pooled_tbl$Std.Error, digits_coef)
  pooled_tbl$t.value   <- round(pooled_tbl$t.value, digits_coef)
  pooled_tbl$df        <- round(pooled_tbl$df, digits_coef)
  pooled_tbl$`P(>|t|)` <- round(pooled_tbl$`P(>|t|)`, digits_p)
  
  if ("RIV" %in% names(pooled_tbl)) pooled_tbl$RIV <- round(pooled_tbl$RIV, 2)
  if ("FMI" %in% names(pooled_tbl)) pooled_tbl$FMI <- round(pooled_tbl$FMI, 2)
  
  # --- Add VIF ---
  if (!is.null(pooled_diagnostics) &&
      !is.null(pooled_diagnostics$pooled_vif) &&
      !is.na(pooled_diagnostics$pooled_vif[1])) {
    
    VIFs <- pooled_diagnostics$pooled_vif
    pooled_tbl$VIF <- round(VIFs[rownames(pooled_tbl)], 2)
  } else {
    pooled_tbl$VIF <- NA
  }
  
  # --- Final coefficient table ---
  coef_table <- pooled_tbl[, c("Estimate", "Std.Error", "t.value", "df",
                               "P(>|t|)", ci_label, "RIV", "FMI", "VIF")]
  
  # =========================================================
  # PART 3: Model-level metrics
  # =========================================================
  if (!is.null(pooled_diagnostics)) {
    model_metrics <- data.frame(
      Metric = c("Nagelkerke_R2", "AIC_mean", "BIC_mean"),
      Value = round(c(
        pooled_diagnostics$pooled_fit$Nagelkerke_mean,
        pooled_diagnostics$pooled_fit$AIC_mean,
        pooled_diagnostics$pooled_fit$BIC_mean
      ), 3)
    )
  } else {
    model_metrics <- NULL
  }
  
  # =========================================================
  # Return
  # =========================================================
  list(
    Coefficients = coef_table,
    ModelMetrics = model_metrics,
    Diagnostics = pooled_diagnostics
  )
}

# Data Prep, Loading Imputation Files and Formatting Datasets --------------------------------------------------------
# Geometric files
Geo_HNI_dat <- read.csv("Path/To/Scaled Geo HNI Data*.csv")
Geo_HNT_dat <- read.csv("Path/To/Scaled Geo HNT Data*.csv")
Geo_RND_dat <- read.csv("Path/To/Scaled Geo RND Data*.csv")
Geo_RNI_dat <- read.csv("Path/To/Scaled Geo RNI Data*.csv")
Geo_RNT_dat <- read.csv("Path/To/Scaled Geo RNT Data*.csv")

# Landmark files
Landmark_HNI_dat <- read.csv("Path/To/Scaled Landmark HNI Data*.csv")
Landmark_HNT_dat <- read.csv("Path/To//Scaled Landmark HNT Data*.csv")
Landmark_RND_dat <- read.csv("Path/To/Scaled Landmark RND Data*.csv")
Landmark_RNI_dat <- read.csv("Path/To/Scaled Landmark RNI Data*.csv")
Landmark_RNT_dat <- read.csv("Path/To/Scaled Landmark RNT Data*.csv")

# Rescaling Geometric Strategy to 4 levels
Geo_HNI_dat$Geometric_Strategy_Four_Levels <- factor(
  ifelse(Geo_HNI_dat$Geometric_Strategy %in% c(3, 4, 5), 5, 
         Geo_HNI_dat$Geometric_Strategy),
  ordered = TRUE
)

Geo_HNI_dat$Child_Gender <- factor(Geo_HNI_dat$Child_Gender, levels = c(0,1))
Geo_HNI_imp_list <- split(Geo_HNI_dat, Geo_HNI_dat$.imp)


Geo_HNT_dat$Geometric_Strategy_Four_Levels <- factor(
  ifelse(Geo_HNT_dat$Geometric_Strategy %in% c(3, 4, 5), 5, 
         Geo_HNT_dat$Geometric_Strategy),
  ordered = TRUE
)

Geo_HNT_dat$Child_Gender <- factor(Geo_HNT_dat$Child_Gender, levels = c(0,1))
Geo_HNT_imp_list <- split(Geo_HNT_dat, Geo_HNT_dat$.imp)

Geo_RND_dat$Geometric_Strategy_Four_Levels <- factor(
  ifelse(Geo_RND_dat$Geometric_Strategy %in% c(3, 4, 5), 5, 
         Geo_RND_dat$Geometric_Strategy),
  ordered = TRUE
)

Geo_RND_dat$Child_Gender <- factor(Geo_RND_dat$Child_Gender, levels = c(0,1))
Geo_RND_imp_list <- split(Geo_RND_dat, Geo_RND_dat$.imp)

Geo_RNI_dat$Geometric_Strategy_Four_Levels <- factor(
  ifelse(Geo_RNI_dat$Geometric_Strategy %in% c(3, 4, 5), 5, 
         Geo_RNI_dat$Geometric_Strategy),
  ordered = TRUE
)

Geo_RNI_dat$Child_Gender <- factor(Geo_RNI_dat$Child_Gender, levels = c(0,1))
Geo_RNI_imp_list <- split(Geo_RNI_dat, Geo_RNI_dat$.imp)

Geo_RNT_dat$Geometric_Strategy_Four_Levels <- factor(
  ifelse(Geo_RNT_dat$Geometric_Strategy %in% c(3, 4, 5), 5, 
         Geo_RNT_dat$Geometric_Strategy),
  ordered = TRUE
)

Geo_RNT_dat$Child_Gender <- factor(Geo_RNT_dat$Child_Gender, levels = c(0,1))
Geo_RNT_imp_list <- split(Geo_RNT_dat, Geo_RNT_dat$.imp)

# Rescaling Landmark Strategy to 5 levels
Landmark_HNI_dat$Featural_Strategy_5_Levels <- factor(
  ifelse(Landmark_HNI_dat$Featural_Strategy %in% c(2, 3), 3,
         ifelse(Landmark_HNI_dat$Featural_Strategy %in% c(7, 8), 8,
                Landmark_HNI_dat$Featural_Strategy)),
  ordered = TRUE
)

Landmark_HNI_dat$Child_Gender <- factor(Landmark_HNI_dat$Child_Gender, levels = c(0,1))
Landmark_HNI_imp_list <- split(Landmark_HNI_dat, Landmark_HNI_dat$.imp)

Landmark_HNT_dat$Featural_Strategy_5_Levels <- factor(
  ifelse(Landmark_HNT_dat$Featural_Strategy %in% c(2, 3), 3,
         ifelse(Landmark_HNT_dat$Featural_Strategy %in% c(7, 8), 8,
                Landmark_HNT_dat$Featural_Strategy)),
  ordered = TRUE
)

Landmark_HNT_dat$Child_Gender <- factor(Landmark_HNT_dat$Child_Gender, levels = c(0,1))
Landmark_HNT_imp_list <- split(Landmark_HNT_dat, Landmark_HNT_dat$.imp)

Landmark_RND_dat$Featural_Strategy_5_Levels <- factor(
  ifelse(Landmark_RND_dat$Featural_Strategy %in% c(2, 3), 3,
         ifelse(Landmark_RND_dat$Featural_Strategy %in% c(7, 8), 8,
                Landmark_RND_dat$Featural_Strategy)),
  ordered = TRUE
)

Landmark_RND_dat$Child_Gender <- factor(Landmark_RND_dat$Child_Gender, levels = c(0,1))
Landmark_RND_imp_list <- split(Landmark_RND_dat, Landmark_RND_dat$.imp)

Landmark_RNI_dat$Featural_Strategy_5_Levels <- factor(
  ifelse(Landmark_RNI_dat$Featural_Strategy %in% c(2, 3), 3,
         ifelse(Landmark_RNI_dat$Featural_Strategy %in% c(7, 8), 8,
                Landmark_RNI_dat$Featural_Strategy)),
  ordered = TRUE
)

Landmark_RNI_dat$Child_Gender <- factor(Landmark_RNI_dat$Child_Gender, levels = c(0,1))
Landmark_RNI_imp_list <- split(Landmark_RNI_dat, Landmark_RNI_dat$.imp)

Landmark_RNT_dat$Featural_Strategy_5_Levels <- factor(
  ifelse(Landmark_RNT_dat$Featural_Strategy %in% c(2, 3), 3,
         ifelse(Landmark_RNT_dat$Featural_Strategy %in% c(7, 8), 8,
                Landmark_RNT_dat$Featural_Strategy)),
  ordered = TRUE
)

Landmark_RNT_dat$Child_Gender <- factor(Landmark_RNT_dat$Child_Gender, levels = c(0,1))
Landmark_RNT_imp_list <- split(Landmark_RNT_dat, Landmark_RNT_dat$.imp)


# Running HNI Geometric Models --------------------------------------------
# Left Anterior HNI
Geo_LA_HNI_Models <- lapply(Geo_HNI_imp_list, function(df) {
  polr(Geometric_Strategy_Four_Levels ~ LA_HNI + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Geo_LA_HNI_coefs <- lapply(Geo_LA_HNI_Models, function(mod) coef(summary(mod)))

Geo_LA_HNI_mitml_list <- as.mitml.result(Geo_LA_HNI_Models)

Geo_LA_HNI_pooled <- testEstimates(Geo_LA_HNI_mitml_list, extra.pairs = TRUE)

Geo_LA_HNI_results <- get_pooled_results(
  pooled_object = Geo_LA_HNI_pooled,
  model_list    = Geo_LA_HNI_Models,
  data_list     = Geo_HNI_imp_list
)

# Right Anterior HNI
Geo_RA_HNI_Models <- lapply(Geo_HNI_imp_list, function(df) {
  polr(Geometric_Strategy_Four_Levels ~ RA_HNI + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Geo_RA_HNI_coefs <- lapply(Geo_RA_HNI_Models, function(mod) coef(summary(mod)))

Geo_RA_HNI_mitml_list <- as.mitml.result(Geo_RA_HNI_Models)

Geo_RA_HNI_pooled <- testEstimates(Geo_RA_HNI_mitml_list, extra.pairs = TRUE)

Geo_RA_HNI_results <- get_pooled_results(
  pooled_object = Geo_RA_HNI_pooled,
  model_list    = Geo_RA_HNI_Models,
  data_list     = Geo_HNI_imp_list
)

# Left Posterior HNI
Geo_LP_HNI_Models <- lapply(Geo_HNI_imp_list, function(df) {
  polr(Geometric_Strategy_Four_Levels ~ LP_HNI + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Geo_LP_HNI_coefs <- lapply(Geo_LP_HNI_Models, function(mod) coef(summary(mod)))

Geo_LP_HNI_mitml_list <- as.mitml.result(Geo_LP_HNI_Models)

Geo_LP_HNI_pooled <- testEstimates(Geo_LP_HNI_mitml_list, extra.pairs = TRUE)

Geo_LP_HNI_results <- get_pooled_results(
  pooled_object = Geo_LP_HNI_pooled,
  model_list    = Geo_LP_HNI_Models,
  data_list     = Geo_HNI_imp_list
)

# Right Posterior HNI
Geo_RP_HNI_Models <- lapply(Geo_HNI_imp_list, function(df) {
  polr(Geometric_Strategy_Four_Levels ~ RP_HNI + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Geo_RP_HNI_coefs <- lapply(Geo_RP_HNI_Models, function(mod) coef(summary(mod)))

Geo_RP_HNI_mitml_list <- as.mitml.result(Geo_RP_HNI_Models)

Geo_RP_HNI_pooled <- testEstimates(Geo_RP_HNI_mitml_list, extra.pairs = TRUE)

Geo_RP_HNI_results <- get_pooled_results(
  pooled_object = Geo_RP_HNI_pooled,
  model_list    = Geo_RP_HNI_Models,
  data_list     = Geo_HNI_imp_list
)

# Left RSC HNI
Geo_L_RSC_HNI_Models <- lapply(Geo_HNI_imp_list, function(df) {
  polr(Geometric_Strategy_Four_Levels ~ Left_RSC_HNI + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Geo_L_RSC_HNI_coefs <- lapply(Geo_L_RSC_HNI_Models, function(mod) coef(summary(mod)))

Geo_L_RSC_HNI_mitml_list <- as.mitml.result(Geo_L_RSC_HNI_Models)

Geo_L_RSC_HNI_pooled <- testEstimates(Geo_L_RSC_HNI_mitml_list, extra.pairs = TRUE)

Geo_L_RSC_HNI_results <- get_pooled_results(
  pooled_object = Geo_L_RSC_HNI_pooled,
  model_list    = Geo_L_RSC_HNI_Models,
  data_list     = Geo_HNI_imp_list
)

# Right RSC HNI
Geo_R_RSC_HNI_Models <- lapply(Geo_HNI_imp_list, function(df) {
  polr(Geometric_Strategy_Four_Levels ~ Right_RSC_HNI + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Geo_R_RSC_HNI_coefs <- lapply(Geo_R_RSC_HNI_Models, function(mod) coef(summary(mod)))

Geo_R_RSC_HNI_mitml_list <- as.mitml.result(Geo_R_RSC_HNI_Models)

Geo_R_RSC_HNI_pooled <- testEstimates(Geo_R_RSC_HNI_mitml_list, extra.pairs = TRUE)

Geo_R_RSC_HNI_results <- get_pooled_results(
  pooled_object = Geo_R_RSC_HNI_pooled,
  model_list    = Geo_R_RSC_HNI_Models,
  data_list     = Geo_HNI_imp_list
)

# Left PHG HNI
Geo_L_PHG_HNI_Models <- lapply(Geo_HNI_imp_list, function(df) {
  polr(Geometric_Strategy_Four_Levels ~ Left_PHG_HNI + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Geo_L_PHG_HNI_coefs <- lapply(Geo_L_PHG_HNI_Models, function(mod) coef(summary(mod)))

Geo_L_PHG_HNI_mitml_list <- as.mitml.result(Geo_L_PHG_HNI_Models)

Geo_L_PHG_HNI_pooled <- testEstimates(Geo_L_PHG_HNI_mitml_list, extra.pairs = TRUE)

Geo_L_PHG_HNI_results <- get_pooled_results(
  pooled_object = Geo_L_PHG_HNI_pooled,
  model_list    = Geo_L_PHG_HNI_Models,
  data_list     = Geo_HNI_imp_list
)

# Right PHG HNI
Geo_R_PHG_HNI_Models <- lapply(Geo_HNI_imp_list, function(df) {
  polr(Geometric_Strategy_Four_Levels ~ Right_PHG_HNI + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Geo_R_PHG_HNI_coefs <- lapply(Geo_R_PHG_HNI_Models, function(mod) coef(summary(mod)))

Geo_R_PHG_HNI_mitml_list <- as.mitml.result(Geo_R_PHG_HNI_Models)

Geo_R_PHG_HNI_pooled <- testEstimates(Geo_R_PHG_HNI_mitml_list, extra.pairs = TRUE)

Geo_R_PHG_HNI_results <- get_pooled_results(
  pooled_object = Geo_R_PHG_HNI_pooled,
  model_list    = Geo_R_PHG_HNI_Models,
  data_list     = Geo_HNI_imp_list
)

# Running HNT Geometric Models --------------------------------------------
# Left Anterior HNT
Geo_LA_HNT_Models <- lapply(Geo_HNT_imp_list, function(df) {
  polr(Geometric_Strategy_Four_Levels ~ LA_HNT + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Geo_LA_HNT_coefs <- lapply(Geo_LA_HNT_Models, function(mod) coef(summary(mod)))

Geo_LA_HNT_mitml_list <- as.mitml.result(Geo_LA_HNT_Models)

Geo_LA_HNT_pooled <- testEstimates(Geo_LA_HNT_mitml_list, extra.pairs = TRUE)

Geo_LA_HNT_results <- get_pooled_results(
  pooled_object = Geo_LA_HNT_pooled,
  model_list    = Geo_LA_HNT_Models,
  data_list     = Geo_HNT_imp_list
)

# Right Anterior HNT
Geo_RA_HNT_Models <- lapply(Geo_HNT_imp_list, function(df) {
  polr(Geometric_Strategy_Four_Levels ~ RA_HNT + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Geo_RA_HNT_coefs <- lapply(Geo_RA_HNT_Models, function(mod) coef(summary(mod)))

Geo_RA_HNT_mitml_list <- as.mitml.result(Geo_RA_HNT_Models)

Geo_RA_HNT_pooled <- testEstimates(Geo_RA_HNT_mitml_list, extra.pairs = TRUE)

Geo_RA_HNT_results <- get_pooled_results(
  pooled_object = Geo_RA_HNT_pooled,
  model_list    = Geo_RA_HNT_Models,
  data_list     = Geo_HNT_imp_list
)

# Left Posterior HNT
Geo_LP_HNT_Models <- lapply(Geo_HNT_imp_list, function(df) {
  polr(Geometric_Strategy_Four_Levels ~ LP_HNT + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Geo_LP_HNT_coefs <- lapply(Geo_LP_HNT_Models, function(mod) coef(summary(mod)))

Geo_LP_HNT_mitml_list <- as.mitml.result(Geo_LP_HNT_Models)

Geo_LP_HNT_pooled <- testEstimates(Geo_LP_HNT_mitml_list, extra.pairs = TRUE)

Geo_LP_HNT_results <- get_pooled_results(
  pooled_object = Geo_LP_HNT_pooled,
  model_list    = Geo_LP_HNT_Models,
  data_list     = Geo_HNT_imp_list
)

# Right Posterior HNT
Geo_RP_HNT_Models <- lapply(Geo_HNT_imp_list, function(df) {
  polr(Geometric_Strategy_Four_Levels ~ RP_HNT + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Geo_RP_HNT_coefs <- lapply(Geo_RP_HNT_Models, function(mod) coef(summary(mod)))

Geo_RP_HNT_mitml_list <- as.mitml.result(Geo_RP_HNT_Models)

Geo_RP_HNT_pooled <- testEstimates(Geo_RP_HNT_mitml_list, extra.pairs = TRUE)

Geo_RP_HNT_results <- get_pooled_results(
  pooled_object = Geo_RP_HNT_pooled,
  model_list    = Geo_RP_HNT_Models,
  data_list     = Geo_HNT_imp_list
)

# Left RSC HNT
Geo_L_RSC_HNT_Models <- lapply(Geo_HNT_imp_list, function(df) {
  polr(Geometric_Strategy_Four_Levels ~ Left_RSC_HNT + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Geo_L_RSC_HNT_coefs <- lapply(Geo_L_RSC_HNT_Models, function(mod) coef(summary(mod)))

Geo_L_RSC_HNT_mitml_list <- as.mitml.result(Geo_L_RSC_HNT_Models)

Geo_L_RSC_HNT_pooled <- testEstimates(Geo_L_RSC_HNT_mitml_list, extra.pairs = TRUE)

Geo_L_RSC_HNT_results <- get_pooled_results(
  pooled_object = Geo_L_RSC_HNT_pooled,
  model_list    = Geo_L_RSC_HNT_Models,
  data_list     = Geo_HNT_imp_list
)

# Right RSC HNT
Geo_R_RSC_HNT_Models <- lapply(Geo_HNT_imp_list, function(df) {
  polr(Geometric_Strategy_Four_Levels ~ Right_RSC_HNT + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Geo_R_RSC_HNT_coefs <- lapply(Geo_R_RSC_HNT_Models, function(mod) coef(summary(mod)))

Geo_R_RSC_HNT_mitml_list <- as.mitml.result(Geo_R_RSC_HNT_Models)

Geo_R_RSC_HNT_pooled <- testEstimates(Geo_R_RSC_HNT_mitml_list, extra.pairs = TRUE)

Geo_R_RSC_HNT_results <- get_pooled_results(
  pooled_object = Geo_R_RSC_HNT_pooled,
  model_list    = Geo_R_RSC_HNT_Models,
  data_list     = Geo_HNT_imp_list
)

# Left PHG HNT
Geo_L_PHG_HNT_Models <- lapply(Geo_HNT_imp_list, function(df) {
  polr(Geometric_Strategy_Four_Levels ~ Left_PHG_HNT + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Geo_L_PHG_HNT_coefs <- lapply(Geo_L_PHG_HNT_Models, function(mod) coef(summary(mod)))

Geo_L_PHG_HNT_mitml_list <- as.mitml.result(Geo_L_PHG_HNT_Models)

Geo_L_PHG_HNT_pooled <- testEstimates(Geo_L_PHG_HNT_mitml_list, extra.pairs = TRUE)

Geo_L_PHG_HNT_results <- get_pooled_results(
  pooled_object = Geo_L_PHG_HNT_pooled,
  model_list    = Geo_L_PHG_HNT_Models,
  data_list     = Geo_HNT_imp_list
)

# Right PHG HNT
Geo_R_PHG_HNT_Models <- lapply(Geo_HNT_imp_list, function(df) {
  polr(Geometric_Strategy_Four_Levels ~ Right_PHG_HNT + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Geo_R_PHG_HNT_coefs <- lapply(Geo_R_PHG_HNT_Models, function(mod) coef(summary(mod)))

Geo_R_PHG_HNT_mitml_list <- as.mitml.result(Geo_R_PHG_HNT_Models)

Geo_R_PHG_HNT_pooled <- testEstimates(Geo_R_PHG_HNT_mitml_list, extra.pairs = TRUE)

Geo_R_PHG_HNT_results <- get_pooled_results(
  pooled_object = Geo_R_PHG_HNT_pooled,
  model_list    = Geo_R_PHG_HNT_Models,
  data_list     = Geo_HNT_imp_list
)

# Running RND Geometric Models --------------------------------------------
# Left Anterior RND
Geo_LA_RND_Models <- lapply(Geo_RND_imp_list, function(df) {
  polr(Geometric_Strategy_Four_Levels ~ LA_RND + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Geo_LA_RND_coefs <- lapply(Geo_LA_RND_Models, function(mod) coef(summary(mod)))

Geo_LA_RND_mitml_list <- as.mitml.result(Geo_LA_RND_Models)

Geo_LA_RND_pooled <- testEstimates(Geo_LA_RND_mitml_list, extra.pairs = TRUE)

Geo_LA_RND_results <- get_pooled_results(
  pooled_object = Geo_LA_RND_pooled,
  model_list    = Geo_LA_RND_Models,
  data_list     = Geo_RND_imp_list
)

# Right Anterior RND
Geo_RA_RND_Models <- lapply(Geo_RND_imp_list, function(df) {
  polr(Geometric_Strategy_Four_Levels ~ RA_RND + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Geo_RA_RND_coefs <- lapply(Geo_RA_RND_Models, function(mod) coef(summary(mod)))

Geo_RA_RND_mitml_list <- as.mitml.result(Geo_RA_RND_Models)

Geo_RA_RND_pooled <- testEstimates(Geo_RA_RND_mitml_list, extra.pairs = TRUE)

Geo_RA_RND_results <- get_pooled_results(
  pooled_object = Geo_RA_RND_pooled,
  model_list    = Geo_RA_RND_Models,
  data_list     = Geo_RND_imp_list
)

# Left Posterior RND
Geo_LP_RND_Models <- lapply(Geo_RND_imp_list, function(df) {
  polr(Geometric_Strategy_Four_Levels ~ LP_RND + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Geo_LP_RND_coefs <- lapply(Geo_LP_RND_Models, function(mod) coef(summary(mod)))

Geo_LP_RND_mitml_list <- as.mitml.result(Geo_LP_RND_Models)

Geo_LP_RND_pooled <- testEstimates(Geo_LP_RND_mitml_list, extra.pairs = TRUE)

Geo_LP_RND_results <- get_pooled_results(
  pooled_object = Geo_LP_RND_pooled,
  model_list    = Geo_LP_RND_Models,
  data_list     = Geo_RND_imp_list
)

# Right Posterior RND
Geo_RP_RND_Models <- lapply(Geo_RND_imp_list, function(df) {
  polr(Geometric_Strategy_Four_Levels ~ RP_RND + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Geo_RP_RND_coefs <- lapply(Geo_RP_RND_Models, function(mod) coef(summary(mod)))

Geo_RP_RND_mitml_list <- as.mitml.result(Geo_RP_RND_Models)

Geo_RP_RND_pooled <- testEstimates(Geo_RP_RND_mitml_list, extra.pairs = TRUE)

Geo_RP_RND_results <- get_pooled_results(
  pooled_object = Geo_RP_RND_pooled,
  model_list    = Geo_RP_RND_Models,
  data_list     = Geo_RND_imp_list
)

# Left RSC RND
Geo_L_RSC_RND_Models <- lapply(Geo_RND_imp_list, function(df) {
  polr(Geometric_Strategy_Four_Levels ~ Left_RSC_RND + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Geo_L_RSC_RND_coefs <- lapply(Geo_L_RSC_RND_Models, function(mod) coef(summary(mod)))

Geo_L_RSC_RND_mitml_list <- as.mitml.result(Geo_L_RSC_RND_Models)

Geo_L_RSC_RND_pooled <- testEstimates(Geo_L_RSC_RND_mitml_list, extra.pairs = TRUE)

Geo_L_RSC_RND_results <- get_pooled_results(
  pooled_object = Geo_L_RSC_RND_pooled,
  model_list    = Geo_L_RSC_RND_Models,
  data_list     = Geo_RND_imp_list
)

# Right RSC RND
Geo_R_RSC_RND_Models <- lapply(Geo_RND_imp_list, function(df) {
  polr(Geometric_Strategy_Four_Levels ~ Right_RSC_RND + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Geo_R_RSC_RND_coefs <- lapply(Geo_R_RSC_RND_Models, function(mod) coef(summary(mod)))

Geo_R_RSC_RND_mitml_list <- as.mitml.result(Geo_R_RSC_RND_Models)

Geo_R_RSC_RND_pooled <- testEstimates(Geo_R_RSC_RND_mitml_list, extra.pairs = TRUE)

Geo_R_RSC_RND_results <- get_pooled_results(
  pooled_object = Geo_R_RSC_RND_pooled,
  model_list    = Geo_R_RSC_RND_Models,
  data_list     = Geo_RND_imp_list
)

# Left PHG RND
Geo_L_PHG_RND_Models <- lapply(Geo_RND_imp_list, function(df) {
  polr(Geometric_Strategy_Four_Levels ~ Left_PHG_RND + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Geo_L_PHG_RND_coefs <- lapply(Geo_L_PHG_RND_Models, function(mod) coef(summary(mod)))

Geo_L_PHG_RND_mitml_list <- as.mitml.result(Geo_L_PHG_RND_Models)

Geo_L_PHG_RND_pooled <- testEstimates(Geo_L_PHG_RND_mitml_list, extra.pairs = TRUE)

Geo_L_PHG_RND_results <- get_pooled_results(
  pooled_object = Geo_L_PHG_RND_pooled,
  model_list    = Geo_L_PHG_RND_Models,
  data_list     = Geo_RND_imp_list
)

# Right PHG RND
Geo_R_PHG_RND_Models <- lapply(Geo_RND_imp_list, function(df) {
  polr(Geometric_Strategy_Four_Levels ~ Right_PHG_RND + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Geo_R_PHG_RND_coefs <- lapply(Geo_R_PHG_RND_Models, function(mod) coef(summary(mod)))

Geo_R_PHG_RND_mitml_list <- as.mitml.result(Geo_R_PHG_RND_Models)

Geo_R_PHG_RND_pooled <- testEstimates(Geo_R_PHG_RND_mitml_list, extra.pairs = TRUE)

Geo_R_PHG_RND_results <- get_pooled_results(
  pooled_object = Geo_R_PHG_RND_pooled,
  model_list    = Geo_R_PHG_RND_Models,
  data_list     = Geo_RND_imp_list
)

# Running RNI Geometric Models --------------------------------------------
# Left Anterior RNI
Geo_LA_RNI_Models <- lapply(Geo_RNI_imp_list, function(df) {
  polr(Geometric_Strategy_Four_Levels ~ LA_RNI + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Geo_LA_RNI_coefs <- lapply(Geo_LA_RNI_Models, function(mod) coef(summary(mod)))

Geo_LA_RNI_mitml_list <- as.mitml.result(Geo_LA_RNI_Models)

Geo_LA_RNI_pooled <- testEstimates(Geo_LA_RNI_mitml_list, extra.pairs = TRUE)

Geo_LA_RNI_results <- get_pooled_results(
  pooled_object = Geo_LA_RNI_pooled,
  model_list    = Geo_LA_RNI_Models,
  data_list     = Geo_RNI_imp_list
)

# Right Anterior RNI
Geo_RA_RNI_Models <- lapply(Geo_RNI_imp_list, function(df) {
  polr(Geometric_Strategy_Four_Levels ~ RA_RNI + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Geo_RA_RNI_coefs <- lapply(Geo_RA_RNI_Models, function(mod) coef(summary(mod)))

Geo_RA_RNI_mitml_list <- as.mitml.result(Geo_RA_RNI_Models)

Geo_RA_RNI_pooled <- testEstimates(Geo_RA_RNI_mitml_list, extra.pairs = TRUE)

Geo_RA_RNI_results <- get_pooled_results(
  pooled_object = Geo_RA_RNI_pooled,
  model_list    = Geo_RA_RNI_Models,
  data_list     = Geo_RNI_imp_list
)

# Left Posterior RNI
Geo_LP_RNI_Models <- lapply(Geo_RNI_imp_list, function(df) {
  polr(Geometric_Strategy_Four_Levels ~ LP_RNI + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Geo_LP_RNI_coefs <- lapply(Geo_LP_RNI_Models, function(mod) coef(summary(mod)))

Geo_LP_RNI_mitml_list <- as.mitml.result(Geo_LP_RNI_Models)

Geo_LP_RNI_pooled <- testEstimates(Geo_LP_RNI_mitml_list, extra.pairs = TRUE)

Geo_LP_RNI_results <- get_pooled_results(
  pooled_object = Geo_LP_RNI_pooled,
  model_list    = Geo_LP_RNI_Models,
  data_list     = Geo_RNI_imp_list
)

# Right Posterior RNI
Geo_RP_RNI_Models <- lapply(Geo_RNI_imp_list, function(df) {
  polr(Geometric_Strategy_Four_Levels ~ RP_RNI + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Geo_RP_RNI_coefs <- lapply(Geo_RP_RNI_Models, function(mod) coef(summary(mod)))

Geo_RP_RNI_mitml_list <- as.mitml.result(Geo_RP_RNI_Models)

Geo_RP_RNI_pooled <- testEstimates(Geo_RP_RNI_mitml_list, extra.pairs = TRUE)

Geo_RP_RNI_results <- get_pooled_results(
  pooled_object = Geo_RP_RNI_pooled,
  model_list    = Geo_RP_RNI_Models,
  data_list     = Geo_RNI_imp_list
)

# Left RSC RNI
Geo_L_RSC_RNI_Models <- lapply(Geo_RNI_imp_list, function(df) {
  polr(Geometric_Strategy_Four_Levels ~ Left_RSC_RNI + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Geo_L_RSC_RNI_coefs <- lapply(Geo_L_RSC_RNI_Models, function(mod) coef(summary(mod)))

Geo_L_RSC_RNI_mitml_list <- as.mitml.result(Geo_L_RSC_RNI_Models)

Geo_L_RSC_RNI_pooled <- testEstimates(Geo_L_RSC_RNI_mitml_list, extra.pairs = TRUE)

Geo_L_RSC_RNI_results <- get_pooled_results(
  pooled_object = Geo_L_RSC_RNI_pooled,
  model_list    = Geo_L_RSC_RNI_Models,
  data_list     = Geo_RNI_imp_list
)

# Right RSC RNI
Geo_R_RSC_RNI_Models <- lapply(Geo_RNI_imp_list, function(df) {
  polr(Geometric_Strategy_Four_Levels ~ Right_RSC_RNI + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Geo_R_RSC_RNI_coefs <- lapply(Geo_R_RSC_RNI_Models, function(mod) coef(summary(mod)))

Geo_R_RSC_RNI_mitml_list <- as.mitml.result(Geo_R_RSC_RNI_Models)

Geo_R_RSC_RNI_pooled <- testEstimates(Geo_R_RSC_RNI_mitml_list, extra.pairs = TRUE)

Geo_R_RSC_RNI_results <- get_pooled_results(
  pooled_object = Geo_R_RSC_RNI_pooled,
  model_list    = Geo_R_RSC_RNI_Models,
  data_list     = Geo_RNI_imp_list
)

# Left PHG RNI
Geo_L_PHG_RNI_Models <- lapply(Geo_RNI_imp_list, function(df) {
  polr(Geometric_Strategy_Four_Levels ~ Left_PHG_RNI + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Geo_L_PHG_RNI_coefs <- lapply(Geo_L_PHG_RNI_Models, function(mod) coef(summary(mod)))

Geo_L_PHG_RNI_mitml_list <- as.mitml.result(Geo_L_PHG_RNI_Models)

Geo_L_PHG_RNI_pooled <- testEstimates(Geo_L_PHG_RNI_mitml_list, extra.pairs = TRUE)

Geo_L_PHG_RNI_results <- get_pooled_results(
  pooled_object = Geo_L_PHG_RNI_pooled,
  model_list    = Geo_L_PHG_RNI_Models,
  data_list     = Geo_RNI_imp_list
)

# Right PHG RNI
Geo_R_PHG_RNI_Models <- lapply(Geo_RNI_imp_list, function(df) {
  polr(Geometric_Strategy_Four_Levels ~ Right_PHG_RNI + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Geo_R_PHG_RNI_coefs <- lapply(Geo_R_PHG_RNI_Models, function(mod) coef(summary(mod)))

Geo_R_PHG_RNI_mitml_list <- as.mitml.result(Geo_R_PHG_RNI_Models)

Geo_R_PHG_RNI_pooled <- testEstimates(Geo_R_PHG_RNI_mitml_list, extra.pairs = TRUE)

Geo_R_PHG_RNI_results <- get_pooled_results(
  pooled_object = Geo_R_PHG_RNI_pooled,
  model_list    = Geo_R_PHG_RNI_Models,
  data_list     = Geo_RNI_imp_list
)

# Running RNT Geometric Models --------------------------------------------
# Left Anterior RNT
Geo_LA_RNT_Models <- lapply(Geo_RNT_imp_list, function(df) {
  polr(Geometric_Strategy_Four_Levels ~ LA_RNT + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Geo_LA_RNT_coefs <- lapply(Geo_LA_RNT_Models, function(mod) coef(summary(mod)))

Geo_LA_RNT_mitml_list <- as.mitml.result(Geo_LA_RNT_Models)

Geo_LA_RNT_pooled <- testEstimates(Geo_LA_RNT_mitml_list, extra.pairs = TRUE)

Geo_LA_RNT_results <- get_pooled_results(
  pooled_object = Geo_LA_RNT_pooled,
  model_list    = Geo_LA_RNT_Models,
  data_list     = Geo_RNT_imp_list
)

# Right Anterior RNT
Geo_RA_RNT_Models <- lapply(Geo_RNT_imp_list, function(df) {
  polr(Geometric_Strategy_Four_Levels ~ RA_RNT + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Geo_RA_RNT_coefs <- lapply(Geo_RA_RNT_Models, function(mod) coef(summary(mod)))

Geo_RA_RNT_mitml_list <- as.mitml.result(Geo_RA_RNT_Models)

Geo_RA_RNT_pooled <- testEstimates(Geo_RA_RNT_mitml_list, extra.pairs = TRUE)

Geo_RA_RNT_results <- get_pooled_results(
  pooled_object = Geo_RA_RNT_pooled,
  model_list    = Geo_RA_RNT_Models,
  data_list     = Geo_RNT_imp_list
)

# Left Posterior RNT
Geo_LP_RNT_Models <- lapply(Geo_RNT_imp_list, function(df) {
  polr(Geometric_Strategy_Four_Levels ~ LP_RNT + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Geo_LP_RNT_coefs <- lapply(Geo_LP_RNT_Models, function(mod) coef(summary(mod)))

Geo_LP_RNT_mitml_list <- as.mitml.result(Geo_LP_RNT_Models)

Geo_LP_RNT_pooled <- testEstimates(Geo_LP_RNT_mitml_list, extra.pairs = TRUE)

Geo_LP_RNT_results <- get_pooled_results(
  pooled_object = Geo_LP_RNT_pooled,
  model_list    = Geo_LP_RNT_Models,
  data_list     = Geo_RNT_imp_list
)

# Right Posterior RNT
Geo_RP_RNT_Models <- lapply(Geo_RNT_imp_list, function(df) {
  polr(Geometric_Strategy_Four_Levels ~ RP_RNT + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Geo_RP_RNT_coefs <- lapply(Geo_RP_RNT_Models, function(mod) coef(summary(mod)))

Geo_RP_RNT_mitml_list <- as.mitml.result(Geo_RP_RNT_Models)

Geo_RP_RNT_pooled <- testEstimates(Geo_RP_RNT_mitml_list, extra.pairs = TRUE)

Geo_RP_RNT_results <- get_pooled_results(
  pooled_object = Geo_RP_RNT_pooled,
  model_list    = Geo_RP_RNT_Models,
  data_list     = Geo_RNT_imp_list
)

# Left RSC RNT
Geo_L_RSC_RNT_Models <- lapply(Geo_RNT_imp_list, function(df) {
  polr(Geometric_Strategy_Four_Levels ~ Left_RSC_RNT + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Geo_L_RSC_RNT_coefs <- lapply(Geo_L_RSC_RNT_Models, function(mod) coef(summary(mod)))

Geo_L_RSC_RNT_mitml_list <- as.mitml.result(Geo_L_RSC_RNT_Models)

Geo_L_RSC_RNT_pooled <- testEstimates(Geo_L_RSC_RNT_mitml_list, extra.pairs = TRUE)

Geo_L_RSC_RNT_results <- get_pooled_results(
  pooled_object = Geo_L_RSC_RNT_pooled,
  model_list    = Geo_L_RSC_RNT_Models,
  data_list     = Geo_RNT_imp_list
)

# Right RSC RNT
Geo_R_RSC_RNT_Models <- lapply(Geo_RNT_imp_list, function(df) {
  polr(Geometric_Strategy_Four_Levels ~ Right_RSC_RNT + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Geo_R_RSC_RNT_coefs <- lapply(Geo_R_RSC_RNT_Models, function(mod) coef(summary(mod)))

Geo_R_RSC_RNT_mitml_list <- as.mitml.result(Geo_R_RSC_RNT_Models)

Geo_R_RSC_RNT_pooled <- testEstimates(Geo_R_RSC_RNT_mitml_list, extra.pairs = TRUE)

Geo_R_RSC_RNT_results <- get_pooled_results(
  pooled_object = Geo_R_RSC_RNT_pooled,
  model_list    = Geo_R_RSC_RNT_Models,
  data_list     = Geo_RNT_imp_list
)

# Left PHG RNT
Geo_L_PHG_RNT_Models <- lapply(Geo_RNT_imp_list, function(df) {
  polr(Geometric_Strategy_Four_Levels ~ Left_PHG_RNT + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Geo_L_PHG_RNT_coefs <- lapply(Geo_L_PHG_RNT_Models, function(mod) coef(summary(mod)))

Geo_L_PHG_RNT_mitml_list <- as.mitml.result(Geo_L_PHG_RNT_Models)

Geo_L_PHG_RNT_pooled <- testEstimates(Geo_L_PHG_RNT_mitml_list, extra.pairs = TRUE)

Geo_L_PHG_RNT_results <- get_pooled_results(
  pooled_object = Geo_L_PHG_RNT_pooled,
  model_list    = Geo_L_PHG_RNT_Models,
  data_list     = Geo_RNT_imp_list
)

# Right PHG RNT
Geo_R_PHG_RNT_Models <- lapply(Geo_RNT_imp_list, function(df) {
  polr(Geometric_Strategy_Four_Levels ~ Right_PHG_RNT + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Geo_R_PHG_RNT_coefs <- lapply(Geo_R_PHG_RNT_Models, function(mod) coef(summary(mod)))

Geo_R_PHG_RNT_mitml_list <- as.mitml.result(Geo_R_PHG_RNT_Models)

Geo_R_PHG_RNT_pooled <- testEstimates(Geo_R_PHG_RNT_mitml_list, extra.pairs = TRUE)

Geo_R_PHG_RNT_results <- get_pooled_results(
  pooled_object = Geo_R_PHG_RNT_pooled,
  model_list    = Geo_R_PHG_RNT_Models,
  data_list     = Geo_RNT_imp_list
)

# Running HNI Landmark Models --------------------------------------------
# Left Anterior HNI
Landmark_LA_HNI_Models <- lapply(Landmark_HNI_imp_list, function(df) {
  polr(Featural_Strategy_5_Levels ~ LA_HNI + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Landmark_LA_HNI_coefs <- lapply(Landmark_LA_HNI_Models, function(mod) coef(summary(mod)))

Landmark_LA_HNI_mitml_list <- as.mitml.result(Landmark_LA_HNI_Models)

Landmark_LA_HNI_pooled <- testEstimates(Landmark_LA_HNI_mitml_list, extra.pairs = TRUE)

Landmark_LA_HNI_results <- get_pooled_results(
  pooled_object = Landmark_LA_HNI_pooled,
  model_list    = Landmark_LA_HNI_Models,
  data_list     = Landmark_HNI_imp_list
)

# Right Anterior HNI
Landmark_RA_HNI_Models <- lapply(Landmark_HNI_imp_list, function(df) {
  polr(Featural_Strategy_5_Levels ~ RA_HNI + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Landmark_RA_HNI_coefs <- lapply(Landmark_RA_HNI_Models, function(mod) coef(summary(mod)))

Landmark_RA_HNI_mitml_list <- as.mitml.result(Landmark_RA_HNI_Models)

Landmark_RA_HNI_pooled <- testEstimates(Landmark_RA_HNI_mitml_list, extra.pairs = TRUE)

Landmark_RA_HNI_results <- get_pooled_results(
  pooled_object = Landmark_RA_HNI_pooled,
  model_list    = Landmark_RA_HNI_Models,
  data_list     = Landmark_HNI_imp_list
)

# Left Posterior HNI
Landmark_LP_HNI_Models <- lapply(Landmark_HNI_imp_list, function(df) {
  polr(Featural_Strategy_5_Levels ~ LP_HNI + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Landmark_LP_HNI_coefs <- lapply(Landmark_LP_HNI_Models, function(mod) coef(summary(mod)))

Landmark_LP_HNI_mitml_list <- as.mitml.result(Landmark_LP_HNI_Models)

Landmark_LP_HNI_pooled <- testEstimates(Landmark_LP_HNI_mitml_list, extra.pairs = TRUE)

Landmark_LP_HNI_results <- get_pooled_results(
  pooled_object = Landmark_LP_HNI_pooled,
  model_list    = Landmark_LP_HNI_Models,
  data_list     = Landmark_HNI_imp_list
)

# Right Posterior HNI
Landmark_RP_HNI_Models <- lapply(Landmark_HNI_imp_list, function(df) {
  polr(Featural_Strategy_5_Levels ~ RP_HNI + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Landmark_RP_HNI_coefs <- lapply(Landmark_RP_HNI_Models, function(mod) coef(summary(mod)))

Landmark_RP_HNI_mitml_list <- as.mitml.result(Landmark_RP_HNI_Models)

Landmark_RP_HNI_pooled <- testEstimates(Landmark_RP_HNI_mitml_list, extra.pairs = TRUE)

Landmark_RP_HNI_results <- get_pooled_results(
  pooled_object = Landmark_RP_HNI_pooled,
  model_list    = Landmark_RP_HNI_Models,
  data_list     = Landmark_HNI_imp_list
)

# Left RSC HNI
Landmark_L_RSC_HNI_Models <- lapply(Landmark_HNI_imp_list, function(df) {
  polr(Featural_Strategy_5_Levels ~ Left_RSC_HNI + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Landmark_L_RSC_HNI_coefs <- lapply(Landmark_L_RSC_HNI_Models, function(mod) coef(summary(mod)))

Landmark_L_RSC_HNI_mitml_list <- as.mitml.result(Landmark_L_RSC_HNI_Models)

Landmark_L_RSC_HNI_pooled <- testEstimates(Landmark_L_RSC_HNI_mitml_list, extra.pairs = TRUE)

Landmark_L_RSC_HNI_results <- get_pooled_results(
  pooled_object = Landmark_L_RSC_HNI_pooled,
  model_list    = Landmark_L_RSC_HNI_Models,
  data_list     = Landmark_HNI_imp_list
)

# Right RSC HNI
Landmark_R_RSC_HNI_Models <- lapply(Landmark_HNI_imp_list, function(df) {
  polr(Featural_Strategy_5_Levels ~ Right_RSC_HNI + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Landmark_R_RSC_HNI_coefs <- lapply(Landmark_R_RSC_HNI_Models, function(mod) coef(summary(mod)))

Landmark_R_RSC_HNI_mitml_list <- as.mitml.result(Landmark_R_RSC_HNI_Models)

Landmark_R_RSC_HNI_pooled <- testEstimates(Landmark_R_RSC_HNI_mitml_list, extra.pairs = TRUE)

Landmark_R_RSC_HNI_results <- get_pooled_results(
  pooled_object = Landmark_R_RSC_HNI_pooled,
  model_list    = Landmark_R_RSC_HNI_Models,
  data_list     = Landmark_HNI_imp_list
)

# Left PHG HNI
Landmark_L_PHG_HNI_Models <- lapply(Landmark_HNI_imp_list, function(df) {
  polr(Featural_Strategy_5_Levels ~ Left_PHG_HNI + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Landmark_L_PHG_HNI_coefs <- lapply(Landmark_L_PHG_HNI_Models, function(mod) coef(summary(mod)))

Landmark_L_PHG_HNI_mitml_list <- as.mitml.result(Landmark_L_PHG_HNI_Models)

Landmark_L_PHG_HNI_pooled <- testEstimates(Landmark_L_PHG_HNI_mitml_list, extra.pairs = TRUE)

Landmark_L_PHG_HNI_results <- get_pooled_results(
  pooled_object = Landmark_L_PHG_HNI_pooled,
  model_list    = Landmark_L_PHG_HNI_Models,
  data_list     = Landmark_HNI_imp_list
)

# Right PHG HNI
Landmark_R_PHG_HNI_Models <- lapply(Landmark_HNI_imp_list, function(df) {
  polr(Featural_Strategy_5_Levels ~ Right_PHG_HNI + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Landmark_R_PHG_HNI_coefs <- lapply(Landmark_R_PHG_HNI_Models, function(mod) coef(summary(mod)))

Landmark_R_PHG_HNI_mitml_list <- as.mitml.result(Landmark_R_PHG_HNI_Models)

Landmark_R_PHG_HNI_pooled <- testEstimates(Landmark_R_PHG_HNI_mitml_list, extra.pairs = TRUE)

Landmark_R_PHG_HNI_results <- get_pooled_results(
  pooled_object = Landmark_R_PHG_HNI_pooled,
  model_list    = Landmark_R_PHG_HNI_Models,
  data_list     = Landmark_HNI_imp_list
)

# Running HNT Landmark Models --------------------------------------------
# Left Anterior HNT
Landmark_LA_HNT_Models <- lapply(Landmark_HNT_imp_list, function(df) {
  polr(Featural_Strategy_5_Levels ~ LA_HNT + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Landmark_LA_HNT_coefs <- lapply(Landmark_LA_HNT_Models, function(mod) coef(summary(mod)))

Landmark_LA_HNT_mitml_list <- as.mitml.result(Landmark_LA_HNT_Models)

Landmark_LA_HNT_pooled <- testEstimates(Landmark_LA_HNT_mitml_list, extra.pairs = TRUE)

Landmark_LA_HNT_results <- get_pooled_results(
  pooled_object = Landmark_LA_HNT_pooled,
  model_list    = Landmark_LA_HNT_Models,
  data_list     = Landmark_HNT_imp_list
)

# Right Anterior HNT
Landmark_RA_HNT_Models <- lapply(Landmark_HNT_imp_list, function(df) {
  polr(Featural_Strategy_5_Levels ~ RA_HNT + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Landmark_RA_HNT_coefs <- lapply(Landmark_RA_HNT_Models, function(mod) coef(summary(mod)))

Landmark_RA_HNT_mitml_list <- as.mitml.result(Landmark_RA_HNT_Models)

Landmark_RA_HNT_pooled <- testEstimates(Landmark_RA_HNT_mitml_list, extra.pairs = TRUE)

Landmark_RA_HNT_results <- get_pooled_results(
  pooled_object = Landmark_RA_HNT_pooled,
  model_list    = Landmark_RA_HNT_Models,
  data_list     = Landmark_HNT_imp_list
)

# Left Posterior HNT
Landmark_LP_HNT_Models <- lapply(Landmark_HNT_imp_list, function(df) {
  polr(Featural_Strategy_5_Levels ~ LP_HNT + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Landmark_LP_HNT_coefs <- lapply(Landmark_LP_HNT_Models, function(mod) coef(summary(mod)))

Landmark_LP_HNT_mitml_list <- as.mitml.result(Landmark_LP_HNT_Models)

Landmark_LP_HNT_pooled <- testEstimates(Landmark_LP_HNT_mitml_list, extra.pairs = TRUE)

Landmark_LP_HNT_results <- get_pooled_results(
  pooled_object = Landmark_LP_HNT_pooled,
  model_list    = Landmark_LP_HNT_Models,
  data_list     = Landmark_HNT_imp_list
)

# Right Posterior HNT
Landmark_RP_HNT_Models <- lapply(Landmark_HNT_imp_list, function(df) {
  polr(Featural_Strategy_5_Levels ~ RP_HNT + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Landmark_RP_HNT_coefs <- lapply(Landmark_RP_HNT_Models, function(mod) coef(summary(mod)))

Landmark_RP_HNT_mitml_list <- as.mitml.result(Landmark_RP_HNT_Models)

Landmark_RP_HNT_pooled <- testEstimates(Landmark_RP_HNT_mitml_list, extra.pairs = TRUE)

Landmark_RP_HNT_results <- get_pooled_results(
  pooled_object = Landmark_RP_HNT_pooled,
  model_list    = Landmark_RP_HNT_Models,
  data_list     = Landmark_HNT_imp_list
)

# Left RSC HNT
Landmark_L_RSC_HNT_Models <- lapply(Landmark_HNT_imp_list, function(df) {
  polr(Featural_Strategy_5_Levels ~ Left_RSC_HNT + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Landmark_L_RSC_HNT_coefs <- lapply(Landmark_L_RSC_HNT_Models, function(mod) coef(summary(mod)))

Landmark_L_RSC_HNT_mitml_list <- as.mitml.result(Landmark_L_RSC_HNT_Models)

Landmark_L_RSC_HNT_pooled <- testEstimates(Landmark_L_RSC_HNT_mitml_list, extra.pairs = TRUE)

Landmark_L_RSC_HNT_results <- get_pooled_results(
  pooled_object = Landmark_L_RSC_HNT_pooled,
  model_list    = Landmark_L_RSC_HNT_Models,
  data_list     = Landmark_HNT_imp_list
)

# Right RSC HNT
Landmark_R_RSC_HNT_Models <- lapply(Landmark_HNT_imp_list, function(df) {
  polr(Featural_Strategy_5_Levels ~ Right_RSC_HNT + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Landmark_R_RSC_HNT_coefs <- lapply(Landmark_R_RSC_HNT_Models, function(mod) coef(summary(mod)))

Landmark_R_RSC_HNT_mitml_list <- as.mitml.result(Landmark_R_RSC_HNT_Models)

Landmark_R_RSC_HNT_pooled <- testEstimates(Landmark_R_RSC_HNT_mitml_list, extra.pairs = TRUE)

Landmark_R_RSC_HNT_results <- get_pooled_results(
  pooled_object = Landmark_R_RSC_HNT_pooled,
  model_list    = Landmark_R_RSC_HNT_Models,
  data_list     = Landmark_HNT_imp_list
)

# Left PHG HNT
Landmark_L_PHG_HNT_Models <- lapply(Landmark_HNT_imp_list, function(df) {
  polr(Featural_Strategy_5_Levels ~ Left_PHG_HNT + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Landmark_L_PHG_HNT_coefs <- lapply(Landmark_L_PHG_HNT_Models, function(mod) coef(summary(mod)))

Landmark_L_PHG_HNT_mitml_list <- as.mitml.result(Landmark_L_PHG_HNT_Models)

Landmark_L_PHG_HNT_pooled <- testEstimates(Landmark_L_PHG_HNT_mitml_list, extra.pairs = TRUE)

Landmark_L_PHG_HNT_results <- get_pooled_results(
  pooled_object = Landmark_L_PHG_HNT_pooled,
  model_list    = Landmark_L_PHG_HNT_Models,
  data_list     = Landmark_HNT_imp_list
)

# Right PHG HNT
Landmark_R_PHG_HNT_Models <- lapply(Landmark_HNT_imp_list, function(df) {
  polr(Featural_Strategy_5_Levels ~ Right_PHG_HNT + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Landmark_R_PHG_HNT_coefs <- lapply(Landmark_R_PHG_HNT_Models, function(mod) coef(summary(mod)))

Landmark_R_PHG_HNT_mitml_list <- as.mitml.result(Landmark_R_PHG_HNT_Models)

Landmark_R_PHG_HNT_pooled <- testEstimates(Landmark_R_PHG_HNT_mitml_list, extra.pairs = TRUE)

Landmark_R_PHG_HNT_results <- get_pooled_results(
  pooled_object = Landmark_R_PHG_HNT_pooled,
  model_list    = Landmark_R_PHG_HNT_Models,
  data_list     = Landmark_HNT_imp_list
)

# Running RND Landmark Models --------------------------------------------
# Left Anterior RND
Landmark_LA_RND_Models <- lapply(Landmark_RND_imp_list, function(df) {
  polr(Featural_Strategy_5_Levels ~ LA_RND + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Landmark_LA_RND_coefs <- lapply(Landmark_LA_RND_Models, function(mod) coef(summary(mod)))

Landmark_LA_RND_mitml_list <- as.mitml.result(Landmark_LA_RND_Models)

Landmark_LA_RND_pooled <- testEstimates(Landmark_LA_RND_mitml_list, extra.pairs = TRUE)

Landmark_LA_RND_results <- get_pooled_results(
  pooled_object = Landmark_LA_RND_pooled,
  model_list    = Landmark_LA_RND_Models,
  data_list     = Landmark_RND_imp_list
)

# Right Anterior RND
Landmark_RA_RND_Models <- lapply(Landmark_RND_imp_list, function(df) {
  polr(Featural_Strategy_5_Levels ~ RA_RND + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Landmark_RA_RND_coefs <- lapply(Landmark_RA_RND_Models, function(mod) coef(summary(mod)))

Landmark_RA_RND_mitml_list <- as.mitml.result(Landmark_RA_RND_Models)

Landmark_RA_RND_pooled <- testEstimates(Landmark_RA_RND_mitml_list, extra.pairs = TRUE)

Landmark_RA_RND_results <- get_pooled_results(
  pooled_object = Landmark_RA_RND_pooled,
  model_list    = Landmark_RA_RND_Models,
  data_list     = Landmark_RND_imp_list
)

# Left Posterior RND
Landmark_LP_RND_Models <- lapply(Landmark_RND_imp_list, function(df) {
  polr(Featural_Strategy_5_Levels ~ LP_RND + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Landmark_LP_RND_coefs <- lapply(Landmark_LP_RND_Models, function(mod) coef(summary(mod)))

Landmark_LP_RND_mitml_list <- as.mitml.result(Landmark_LP_RND_Models)

Landmark_LP_RND_pooled <- testEstimates(Landmark_LP_RND_mitml_list, extra.pairs = TRUE)

Landmark_LP_RND_results <- get_pooled_results(
  pooled_object = Landmark_LP_RND_pooled,
  model_list    = Landmark_LP_RND_Models,
  data_list     = Landmark_RND_imp_list
)

# Right Posterior RND
Landmark_RP_RND_Models <- lapply(Landmark_RND_imp_list, function(df) {
  polr(Featural_Strategy_5_Levels ~ RP_RND + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Landmark_RP_RND_coefs <- lapply(Landmark_RP_RND_Models, function(mod) coef(summary(mod)))

Landmark_RP_RND_mitml_list <- as.mitml.result(Landmark_RP_RND_Models)

Landmark_RP_RND_pooled <- testEstimates(Landmark_RP_RND_mitml_list, extra.pairs = TRUE)

Landmark_RP_RND_results <- get_pooled_results(
  pooled_object = Landmark_RP_RND_pooled,
  model_list    = Landmark_RP_RND_Models,
  data_list     = Landmark_RND_imp_list
)

# Left RSC RND
Landmark_L_RSC_RND_Models <- lapply(Landmark_RND_imp_list, function(df) {
  polr(Featural_Strategy_5_Levels ~ Left_RSC_RND + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Landmark_L_RSC_RND_coefs <- lapply(Landmark_L_RSC_RND_Models, function(mod) coef(summary(mod)))

Landmark_L_RSC_RND_mitml_list <- as.mitml.result(Landmark_L_RSC_RND_Models)

Landmark_L_RSC_RND_pooled <- testEstimates(Landmark_L_RSC_RND_mitml_list, extra.pairs = TRUE)

Landmark_L_RSC_RND_results <- get_pooled_results(
  pooled_object = Landmark_L_RSC_RND_pooled,
  model_list    = Landmark_L_RSC_RND_Models,
  data_list     = Landmark_RND_imp_list
)

# Right RSC RND
Landmark_R_RSC_RND_Models <- lapply(Landmark_RND_imp_list, function(df) {
  polr(Featural_Strategy_5_Levels ~ Right_RSC_RND + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Landmark_R_RSC_RND_coefs <- lapply(Landmark_R_RSC_RND_Models, function(mod) coef(summary(mod)))

Landmark_R_RSC_RND_mitml_list <- as.mitml.result(Landmark_R_RSC_RND_Models)

Landmark_R_RSC_RND_pooled <- testEstimates(Landmark_R_RSC_RND_mitml_list, extra.pairs = TRUE)

Landmark_R_RSC_RND_results <- get_pooled_results(
  pooled_object = Landmark_R_RSC_RND_pooled,
  model_list    = Landmark_R_RSC_RND_Models,
  data_list     = Landmark_RND_imp_list
)

# Left PHG RND
Landmark_L_PHG_RND_Models <- lapply(Landmark_RND_imp_list, function(df) {
  polr(Featural_Strategy_5_Levels ~ Left_PHG_RND + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Landmark_L_PHG_RND_coefs <- lapply(Landmark_L_PHG_RND_Models, function(mod) coef(summary(mod)))

Landmark_L_PHG_RND_mitml_list <- as.mitml.result(Landmark_L_PHG_RND_Models)

Landmark_L_PHG_RND_pooled <- testEstimates(Landmark_L_PHG_RND_mitml_list, extra.pairs = TRUE)

Landmark_L_PHG_RND_results <- get_pooled_results(
  pooled_object = Landmark_L_PHG_RND_pooled,
  model_list    = Landmark_L_PHG_RND_Models,
  data_list     = Landmark_RND_imp_list
)

# Right PHG RND
Landmark_R_PHG_RND_Models <- lapply(Landmark_RND_imp_list, function(df) {
  polr(Featural_Strategy_5_Levels ~ Right_PHG_RND + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Landmark_R_PHG_RND_coefs <- lapply(Landmark_R_PHG_RND_Models, function(mod) coef(summary(mod)))

Landmark_R_PHG_RND_mitml_list <- as.mitml.result(Landmark_R_PHG_RND_Models)

Landmark_R_PHG_RND_pooled <- testEstimates(Landmark_R_PHG_RND_mitml_list, extra.pairs = TRUE)

Landmark_R_PHG_RND_results <- get_pooled_results(
  pooled_object = Landmark_R_PHG_RND_pooled,
  model_list    = Landmark_R_PHG_RND_Models,
  data_list     = Landmark_RND_imp_list
)

# Running RNI Landmark Models --------------------------------------------
# Left Anterior RNI
Landmark_LA_RNI_Models <- lapply(Landmark_RNI_imp_list, function(df) {
  polr(Featural_Strategy_5_Levels ~ LA_RNI + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Landmark_LA_RNI_coefs <- lapply(Landmark_LA_RNI_Models, function(mod) coef(summary(mod)))

Landmark_LA_RNI_mitml_list <- as.mitml.result(Landmark_LA_RNI_Models)

Landmark_LA_RNI_pooled <- testEstimates(Landmark_LA_RNI_mitml_list, extra.pairs = TRUE)

Landmark_LA_RNI_results <- get_pooled_results(
  pooled_object = Landmark_LA_RNI_pooled,
  model_list    = Landmark_LA_RNI_Models,
  data_list     = Landmark_RNI_imp_list
)

# Right Anterior RNI
Landmark_RA_RNI_Models <- lapply(Landmark_RNI_imp_list, function(df) {
  polr(Featural_Strategy_5_Levels ~ RA_RNI + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Landmark_RA_RNI_coefs <- lapply(Landmark_RA_RNI_Models, function(mod) coef(summary(mod)))

Landmark_RA_RNI_mitml_list <- as.mitml.result(Landmark_RA_RNI_Models)

Landmark_RA_RNI_pooled <- testEstimates(Landmark_RA_RNI_mitml_list, extra.pairs = TRUE)

Landmark_RA_RNI_results <- get_pooled_results(
  pooled_object = Landmark_RA_RNI_pooled,
  model_list    = Landmark_RA_RNI_Models,
  data_list     = Landmark_RNI_imp_list
)

# Left Posterior RNI
Landmark_LP_RNI_Models <- lapply(Landmark_RNI_imp_list, function(df) {
  polr(Featural_Strategy_5_Levels ~ LP_RNI + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Landmark_LP_RNI_coefs <- lapply(Landmark_LP_RNI_Models, function(mod) coef(summary(mod)))

Landmark_LP_RNI_mitml_list <- as.mitml.result(Landmark_LP_RNI_Models)

Landmark_LP_RNI_pooled <- testEstimates(Landmark_LP_RNI_mitml_list, extra.pairs = TRUE)

Landmark_LP_RNI_results <- get_pooled_results(
  pooled_object = Landmark_LP_RNI_pooled,
  model_list    = Landmark_LP_RNI_Models,
  data_list     = Landmark_RNI_imp_list
)

# Right Posterior RNI
Landmark_RP_RNI_Models <- lapply(Landmark_RNI_imp_list, function(df) {
  polr(Featural_Strategy_5_Levels ~ RP_RNI + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Landmark_RP_RNI_coefs <- lapply(Landmark_RP_RNI_Models, function(mod) coef(summary(mod)))

Landmark_RP_RNI_mitml_list <- as.mitml.result(Landmark_RP_RNI_Models)

Landmark_RP_RNI_pooled <- testEstimates(Landmark_RP_RNI_mitml_list, extra.pairs = TRUE)

Landmark_RP_RNI_results <- get_pooled_results(
  pooled_object = Landmark_RP_RNI_pooled,
  model_list    = Landmark_RP_RNI_Models,
  data_list     = Landmark_RNI_imp_list
)

# Left RSC RNI
Landmark_L_RSC_RNI_Models <- lapply(Landmark_RNI_imp_list, function(df) {
  polr(Featural_Strategy_5_Levels ~ Left_RSC_RNI + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Landmark_L_RSC_RNI_coefs <- lapply(Landmark_L_RSC_RNI_Models, function(mod) coef(summary(mod)))

Landmark_L_RSC_RNI_mitml_list <- as.mitml.result(Landmark_L_RSC_RNI_Models)

Landmark_L_RSC_RNI_pooled <- testEstimates(Landmark_L_RSC_RNI_mitml_list, extra.pairs = TRUE)

Landmark_L_RSC_RNI_results <- get_pooled_results(
  pooled_object = Landmark_L_RSC_RNI_pooled,
  model_list    = Landmark_L_RSC_RNI_Models,
  data_list     = Landmark_RNI_imp_list
)

# Right RSC RNI
Landmark_R_RSC_RNI_Models <- lapply(Landmark_RNI_imp_list, function(df) {
  polr(Featural_Strategy_5_Levels ~ Right_RSC_RNI + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Landmark_R_RSC_RNI_coefs <- lapply(Landmark_R_RSC_RNI_Models, function(mod) coef(summary(mod)))

Landmark_R_RSC_RNI_mitml_list <- as.mitml.result(Landmark_R_RSC_RNI_Models)

Landmark_R_RSC_RNI_pooled <- testEstimates(Landmark_R_RSC_RNI_mitml_list, extra.pairs = TRUE)

Landmark_R_RSC_RNI_results <- get_pooled_results(
  pooled_object = Landmark_R_RSC_RNI_pooled,
  model_list    = Landmark_R_RSC_RNI_Models,
  data_list     = Landmark_RNI_imp_list
)

# Left PHG RNI
Landmark_L_PHG_RNI_Models <- lapply(Landmark_RNI_imp_list, function(df) {
  polr(Featural_Strategy_5_Levels ~ Left_PHG_RNI + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Landmark_L_PHG_RNI_coefs <- lapply(Landmark_L_PHG_RNI_Models, function(mod) coef(summary(mod)))

Landmark_L_PHG_RNI_mitml_list <- as.mitml.result(Landmark_L_PHG_RNI_Models)

Landmark_L_PHG_RNI_pooled <- testEstimates(Landmark_L_PHG_RNI_mitml_list, extra.pairs = TRUE)

Landmark_L_PHG_RNI_results <- get_pooled_results(
  pooled_object = Landmark_L_PHG_RNI_pooled,
  model_list    = Landmark_L_PHG_RNI_Models,
  data_list     = Landmark_RNI_imp_list
)

# Right PHG RNI
Landmark_R_PHG_RNI_Models <- lapply(Landmark_RNI_imp_list, function(df) {
  polr(Featural_Strategy_5_Levels ~ Right_PHG_RNI + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Landmark_R_PHG_RNI_coefs <- lapply(Landmark_R_PHG_RNI_Models, function(mod) coef(summary(mod)))

Landmark_R_PHG_RNI_mitml_list <- as.mitml.result(Landmark_R_PHG_RNI_Models)

Landmark_R_PHG_RNI_pooled <- testEstimates(Landmark_R_PHG_RNI_mitml_list, extra.pairs = TRUE)

Landmark_R_PHG_RNI_results <- get_pooled_results(
  pooled_object = Landmark_R_PHG_RNI_pooled,
  model_list    = Landmark_R_PHG_RNI_Models,
  data_list     = Landmark_RNI_imp_list
)

# Running RNT Landmark Models --------------------------------------------
# Left Anterior RNT
Landmark_LA_RNT_Models <- lapply(Landmark_RNT_imp_list, function(df) {
  polr(Featural_Strategy_5_Levels ~ LA_RNT + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Landmark_LA_RNT_coefs <- lapply(Landmark_LA_RNT_Models, function(mod) coef(summary(mod)))

Landmark_LA_RNT_mitml_list <- as.mitml.result(Landmark_LA_RNT_Models)

Landmark_LA_RNT_pooled <- testEstimates(Landmark_LA_RNT_mitml_list, extra.pairs = TRUE)

Landmark_LA_RNT_results <- get_pooled_results(
  pooled_object = Landmark_LA_RNT_pooled,
  model_list    = Landmark_LA_RNT_Models,
  data_list     = Landmark_RNT_imp_list
)

# Right Anterior RNT
Landmark_RA_RNT_Models <- lapply(Landmark_RNT_imp_list, function(df) {
  polr(Featural_Strategy_5_Levels ~ RA_RNT + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Landmark_RA_RNT_coefs <- lapply(Landmark_RA_RNT_Models, function(mod) coef(summary(mod)))

Landmark_RA_RNT_mitml_list <- as.mitml.result(Landmark_RA_RNT_Models)

Landmark_RA_RNT_pooled <- testEstimates(Landmark_RA_RNT_mitml_list, extra.pairs = TRUE)

Landmark_RA_RNT_results <- get_pooled_results(
  pooled_object = Landmark_RA_RNT_pooled,
  model_list    = Landmark_RA_RNT_Models,
  data_list     = Landmark_RNT_imp_list
)

# Left Posterior RNT
Landmark_LP_RNT_Models <- lapply(Landmark_RNT_imp_list, function(df) {
  polr(Featural_Strategy_5_Levels ~ LP_RNT + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Landmark_LP_RNT_coefs <- lapply(Landmark_LP_RNT_Models, function(mod) coef(summary(mod)))

Landmark_LP_RNT_mitml_list <- as.mitml.result(Landmark_LP_RNT_Models)

Landmark_LP_RNT_pooled <- testEstimates(Landmark_LP_RNT_mitml_list, extra.pairs = TRUE)

Landmark_LP_RNT_results <- get_pooled_results(
  pooled_object = Landmark_LP_RNT_pooled,
  model_list    = Landmark_LP_RNT_Models,
  data_list     = Landmark_RNT_imp_list
)

# Right Posterior RNT
Landmark_RP_RNT_Models <- lapply(Landmark_RNT_imp_list, function(df) {
  polr(Featural_Strategy_5_Levels ~ RP_RNT + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Landmark_RP_RNT_coefs <- lapply(Landmark_RP_RNT_Models, function(mod) coef(summary(mod)))

Landmark_RP_RNT_mitml_list <- as.mitml.result(Landmark_RP_RNT_Models)

Landmark_RP_RNT_pooled <- testEstimates(Landmark_RP_RNT_mitml_list, extra.pairs = TRUE)

Landmark_RP_RNT_results <- get_pooled_results(
  pooled_object = Landmark_RP_RNT_pooled,
  model_list    = Landmark_RP_RNT_Models,
  data_list     = Landmark_RNT_imp_list
)

# Left RSC RNT
Landmark_L_RSC_RNT_Models <- lapply(Landmark_RNT_imp_list, function(df) {
  polr(Featural_Strategy_5_Levels ~ Left_RSC_RNT + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Landmark_L_RSC_RNT_coefs <- lapply(Landmark_L_RSC_RNT_Models, function(mod) coef(summary(mod)))

Landmark_L_RSC_RNT_mitml_list <- as.mitml.result(Landmark_L_RSC_RNT_Models)

Landmark_L_RSC_RNT_pooled <- testEstimates(Landmark_L_RSC_RNT_mitml_list, extra.pairs = TRUE)

Landmark_L_RSC_RNT_results <- get_pooled_results(
  pooled_object = Landmark_L_RSC_RNT_pooled,
  model_list    = Landmark_L_RSC_RNT_Models,
  data_list     = Landmark_RNT_imp_list
)

# Right RSC RNT
Landmark_R_RSC_RNT_Models <- lapply(Landmark_RNT_imp_list, function(df) {
  polr(Featural_Strategy_5_Levels ~ Right_RSC_RNT + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Landmark_R_RSC_RNT_coefs <- lapply(Landmark_R_RSC_RNT_Models, function(mod) coef(summary(mod)))

Landmark_R_RSC_RNT_mitml_list <- as.mitml.result(Landmark_R_RSC_RNT_Models)

Landmark_R_RSC_RNT_pooled <- testEstimates(Landmark_R_RSC_RNT_mitml_list, extra.pairs = TRUE)

Landmark_R_RSC_RNT_results <- get_pooled_results(
  pooled_object = Landmark_R_RSC_RNT_pooled,
  model_list    = Landmark_R_RSC_RNT_Models,
  data_list     = Landmark_RNT_imp_list
)

# Left PHG RNT
Landmark_L_PHG_RNT_Models <- lapply(Landmark_RNT_imp_list, function(df) {
  polr(Featural_Strategy_5_Levels ~ Left_PHG_RNT + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Landmark_L_PHG_RNT_coefs <- lapply(Landmark_L_PHG_RNT_Models, function(mod) coef(summary(mod)))

Landmark_L_PHG_RNT_mitml_list <- as.mitml.result(Landmark_L_PHG_RNT_Models)

Landmark_L_PHG_RNT_pooled <- testEstimates(Landmark_L_PHG_RNT_mitml_list, extra.pairs = TRUE)

Landmark_L_PHG_RNT_results <- get_pooled_results(
  pooled_object = Landmark_L_PHG_RNT_pooled,
  model_list    = Landmark_L_PHG_RNT_Models,
  data_list     = Landmark_RNT_imp_list
)

# Right PHG RNT
Landmark_R_PHG_RNT_Models <- lapply(Landmark_RNT_imp_list, function(df) {
  polr(Featural_Strategy_5_Levels ~ Right_PHG_RNT + Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Landmark_R_PHG_RNT_coefs <- lapply(Landmark_R_PHG_RNT_Models, function(mod) coef(summary(mod)))

Landmark_R_PHG_RNT_mitml_list <- as.mitml.result(Landmark_R_PHG_RNT_Models)

Landmark_R_PHG_RNT_pooled <- testEstimates(Landmark_R_PHG_RNT_mitml_list, extra.pairs = TRUE)

Landmark_R_PHG_RNT_results <- get_pooled_results(
  pooled_object = Landmark_R_PHG_RNT_pooled,
  model_list    = Landmark_R_PHG_RNT_Models,
  data_list     = Landmark_RNT_imp_list
)

# Calling Results Tables --------------------------------------------------
# Geo and HNI
Geo_LA_HNI_results$Coefficients
Geo_RA_HNI_results$Coefficients
Geo_LP_HNI_results$Coefficients
Geo_RP_HNI_results$Coefficients
Geo_L_RSC_HNI_results$Coefficients
Geo_R_RSC_HNI_results$Coefficients
Geo_L_PHG_HNI_results$Coefficients
Geo_R_PHG_HNI_results$Coefficients

# Geo and HNT
Geo_LA_HNT_results$Coefficients
Geo_RA_HNT_results$Coefficients
Geo_LP_HNT_results$Coefficients
Geo_RP_HNT_results$Coefficients
Geo_L_RSC_HNT_results$Coefficients
Geo_R_RSC_HNT_results$Coefficients
Geo_L_PHG_HNT_results$Coefficients
Geo_R_PHG_HNT_results$Coefficients

# Geo and RND
Geo_LA_RND_results$Coefficients
Geo_RA_RND_results$Coefficients
Geo_LP_RND_results$Coefficients
Geo_RP_RND_results$Coefficients
Geo_L_RSC_RND_results$Coefficients
Geo_R_RSC_RND_results$Coefficients
Geo_L_PHG_RND_results$Coefficients
Geo_R_PHG_RND_results$Coefficients

# Geo and RNI
Geo_LA_RNI_results$Coefficients
Geo_RA_RNI_results$Coefficients
Geo_LP_RNI_results$Coefficients
Geo_RP_RNI_results$Coefficients
Geo_L_RSC_RNI_results$Coefficients
Geo_R_RSC_RNI_results$Coefficients
Geo_L_PHG_RNI_results$Coefficients
Geo_R_PHG_RNI_results$Coefficients

# Geo and RNT
Geo_LA_RNT_results$Coefficients
Geo_RA_RNT_results$Coefficients
Geo_LP_RNT_results$Coefficients
Geo_RP_RNT_results$Coefficients
Geo_L_RSC_RNT_results$Coefficients
Geo_R_RSC_RNT_results$Coefficients
Geo_L_PHG_RNT_results$Coefficients
Geo_R_PHG_RNT_results$Coefficients

# Landmark and HNI
Landmark_LA_HNI_results$Coefficients
Landmark_RA_HNI_results$Coefficients
Landmark_LP_HNI_results$Coefficients
Landmark_RP_HNI_results$Coefficients
Landmark_L_RSC_HNI_results$Coefficients
Landmark_R_RSC_HNI_results$Coefficients
Landmark_L_PHG_HNI_results$Coefficients
Landmark_R_PHG_HNI_results$Coefficients

# Landmark and HNT
Landmark_LA_HNT_results$Coefficients
Landmark_RA_HNT_results$Coefficients # Age
Landmark_LP_HNT_results$Coefficients # Age
Landmark_RP_HNT_results$Coefficients
Landmark_L_RSC_HNT_results$Coefficients # Age
Landmark_R_RSC_HNT_results$Coefficients
Landmark_L_PHG_HNT_results$Coefficients
Landmark_R_PHG_HNT_results$Coefficients

# Landmark and RND
Landmark_LA_RND_results$Coefficients # Age
Landmark_RA_RND_results$Coefficients
Landmark_LP_RND_results$Coefficients # Age
Landmark_RP_RND_results$Coefficients
Landmark_L_RSC_RND_results$Coefficients # Age 
Landmark_R_RSC_RND_results$Coefficients # Age and trending effect 
Landmark_L_PHG_RND_results$Coefficients
Landmark_R_PHG_RND_results$Coefficients

# Landmark and RNI
Landmark_LA_RNI_results$Coefficients # Age 
Landmark_RA_RNI_results$Coefficients # Age 
Landmark_LP_RNI_results$Coefficients # LP RNI and Age
Landmark_RP_RNI_results$Coefficients # Age and trending effect
Landmark_L_RSC_RNI_results$Coefficients
Landmark_R_RSC_RNI_results$Coefficients
Landmark_L_PHG_RNI_results$Coefficients
Landmark_R_PHG_RNI_results$Coefficients

# Landmark and RNT
Landmark_LA_RNT_results$Coefficients # Age 
Landmark_RA_RNT_results$Coefficients # Age 
Landmark_LP_RNT_results$Coefficients # Age 
Landmark_RP_RNT_results$Coefficients
Landmark_L_RSC_RNT_results$Coefficients
Landmark_R_RSC_RNT_results$Coefficients
Landmark_L_PHG_RNT_results$Coefficients
Landmark_R_PHG_RNT_results$Coefficients


# Checking for Interactions -----------------------------------------------
# Left Posterior RNI x Age
Landmark_LP_RNIxAge_Models <- lapply(Landmark_RNI_imp_list, function(df) {
  polr(Featural_Strategy_5_Levels ~ LP_RNI*Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Landmark_LP_RNIxAge_coefs <- lapply(Landmark_LP_RNIxAge_Models, function(mod) coef(summary(mod)))

Landmark_LP_RNIxAge_mitml_list <- as.mitml.result(Landmark_LP_RNIxAge_Models)

Landmark_LP_RNIxAge_pooled <- testEstimates(Landmark_LP_RNIxAge_mitml_list, extra.pairs = TRUE)

Landmark_LP_RNIxAge_results <- get_pooled_results(
  pooled_object = Landmark_LP_RNIxAge_pooled,
  model_list    = Landmark_LP_RNIxAge_Models,
  data_list     = Landmark_RNI_imp_list
)

Landmark_LP_RNIxAge_results$Coefficients

# Right Posterior RNI x Age
Landmark_RP_RNIxAge_Models <- lapply(Landmark_RNI_imp_list, function(df) {
  polr(Featural_Strategy_5_Levels ~ RP_RNI*Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Landmark_RP_RNIxAge_coefs <- lapply(Landmark_RP_RNIxAge_Models, function(mod) coef(summary(mod)))

Landmark_RP_RNIxAge_mitml_list <- as.mitml.result(Landmark_RP_RNIxAge_Models)

Landmark_RP_RNIxAge_pooled <- testEstimates(Landmark_RP_RNIxAge_mitml_list, extra.pairs = TRUE)

Landmark_RP_RNIxAge_results <- get_pooled_results(
  pooled_object = Landmark_RP_RNIxAge_pooled,
  model_list    = Landmark_RP_RNIxAge_Models,
  data_list     = Landmark_RNI_imp_list
)

Landmark_RP_RNIxAge_results$Coefficients


# Right RSC RND x Age
Landmark_R_RSC_RNDxAge_Models <- lapply(Landmark_RND_imp_list, function(df) {
  polr(Featural_Strategy_5_Levels ~ Right_RSC_RND*Age_Months + Mean_FD + Child_Gender + 
         Parent_Ed_Cont, data = df, method = "probit", Hess = TRUE)
})

Landmark_R_RSC_RNDxAge_coefs <- lapply(Landmark_R_RSC_RNDxAge_Models, function(mod) coef(summary(mod)))

Landmark_R_RSC_RNDxAge_mitml_list <- as.mitml.result(Landmark_R_RSC_RNDxAge_Models)

Landmark_R_RSC_RNDxAge_pooled <- testEstimates(Landmark_R_RSC_RNDxAge_mitml_list, extra.pairs = TRUE)

Landmark_R_RSC_RNDxAge_results <- get_pooled_results(
  pooled_object = Landmark_R_RSC_RNDxAge_pooled,
  model_list    = Landmark_R_RSC_RNDxAge_Models,
  data_list     = Landmark_RND_imp_list
)

Landmark_R_RSC_RNDxAge_results$Coefficients

# Function for Writing Full Tables -----------------------------------------------------
write_pooled_results_csv <- function(pooled_results, filename) {
  # -------------------------------
  # 1. Remove internal data_list if present
  # -------------------------------
  results_to_save <- pooled_results
  if (!is.null(results_to_save$Diagnostics) && "data_list" %in% names(results_to_save$Diagnostics)) {
    results_to_save$Diagnostics$data_list <- NULL
  }
  
  # -------------------------------
  # 2. Extract coefficient table
  # -------------------------------
  coef_tbl <- results_to_save$Coefficients
  
  # Ensure Predictor names are a column
  if (!"Predictor" %in% colnames(coef_tbl)) {
    coef_tbl$Predictor <- rownames(coef_tbl)
    coef_tbl <- coef_tbl[, c("Predictor", setdiff(names(coef_tbl), "Predictor"))]
  }
  
  # -------------------------------
  # 3. Prepare model metrics to append
  # -------------------------------
  metrics_tbl <- results_to_save$ModelMetrics
  if (!is.null(metrics_tbl)) {
    # Empty table with same columns as coefficients
    metrics_placeholder <- coef_tbl[0, , drop = FALSE]
    
    # Fill Predictor with metric names, Estimate with values, rest NA
    metrics_filled <- do.call(rbind, lapply(1:nrow(metrics_tbl), function(i) {
      row <- metrics_placeholder[1, , drop = FALSE]
      row[] <- NA
      row$Predictor <- metrics_tbl$Metric[i]
      row$Estimate  <- metrics_tbl$Value[i]
      row
    }))
    
    # Combine coefficients and metrics
    final_table <- rbind(coef_tbl, metrics_filled)
  } else {
    final_table <- coef_tbl
  }
  
  # -------------------------------
  # 4. Write to CSV
  # -------------------------------
  write.csv(final_table, filename, row.names = FALSE)
  cat("APA-ready CSV written:", filename, "\n")
}

# Writing Full Tables ----------------------------------------------------------
# Geometric HNI
write_pooled_results_csv(Geo_LA_HNI_results, "Path/To/Geo LA HNI.csv")
write_pooled_results_csv(Geo_RA_HNI_results, "Path/To/Geo RA HNI.csv")
write_pooled_results_csv(Geo_LP_HNI_results, "Path/To/Geo LP HNI.csv")
write_pooled_results_csv(Geo_RP_HNI_results, "Path/To/Geo RP HNI.csv")
write_pooled_results_csv(Geo_L_PHG_HNI_results, "Path/To/Geo L_PHG HNI.csv")
write_pooled_results_csv(Geo_R_PHG_HNI_results, "Path/To/Geo R_PHG HNI.csv")
write_pooled_results_csv(Geo_L_RSC_HNI_results, "Path/To/Geo L_RSC HNI.csv")
write_pooled_results_csv(Geo_R_RSC_HNI_results, "Path/To/Geo R_RSC HNI.csv")

# Geometric HNT
write_pooled_results_csv(Geo_LA_HNT_results, "Path/To/Geo LA HNT.csv")
write_pooled_results_csv(Geo_RA_HNT_results, "Path/To/Geo RA HNT.csv")
write_pooled_results_csv(Geo_LP_HNT_results, "Path/To/Geo LP HNT.csv")
write_pooled_results_csv(Geo_RP_HNT_results, "Path/To/Geo RP HNT.csv")
write_pooled_results_csv(Geo_L_PHG_HNT_results, "Path/To/Geo L_PHG HNT.csv")
write_pooled_results_csv(Geo_R_PHG_HNT_results, "Path/To/Geo R_PHG HNT.csv")
write_pooled_results_csv(Geo_L_RSC_HNT_results, "Path/To/Geo L_RSC HNT.csv")
write_pooled_results_csv(Geo_R_RSC_HNT_results, "Path/To/Geo R_RSC HNT.csv")

# Geometric RNI
write_pooled_results_csv(Geo_LA_RNI_results, "Path/To/Geo LA RNI.csv")
write_pooled_results_csv(Geo_RA_RNI_results, "Path/To/Geo RA RNI.csv")
write_pooled_results_csv(Geo_LP_RNI_results, "Path/To/Geo LP RNI.csv")
write_pooled_results_csv(Geo_RP_RNI_results, "Path/To/Geo RP RNI.csv")
write_pooled_results_csv(Geo_L_PHG_RNI_results, "Path/To/Geo L_PHG RNI.csv")
write_pooled_results_csv(Geo_R_PHG_RNI_results, "Path/To/Geo R_PHG RNI.csv")
write_pooled_results_csv(Geo_L_RSC_RNI_results, "Path/To/Geo L_RSC RNI.csv")
write_pooled_results_csv(Geo_R_RSC_RNI_results, "Path/To/Geo R_RSC RNI.csv")

# Geometric RND
write_pooled_results_csv(Geo_LA_RND_results, "Path/To/Geo LA RND.csv")
write_pooled_results_csv(Geo_RA_RND_results, "Path/To/Geo RA RND.csv")
write_pooled_results_csv(Geo_LP_RND_results, "Path/To/Geo LP RND.csv")
write_pooled_results_csv(Geo_RP_RND_results, "Path/To/Geo RP RND.csv")
write_pooled_results_csv(Geo_L_PHG_RND_results, "Path/To/Geo L_PHG RND.csv")
write_pooled_results_csv(Geo_R_PHG_RND_results, "Path/To/Geo R_PHG RND.csv")
write_pooled_results_csv(Geo_L_RSC_RND_results, "Path/To/Geo L_RSC RND.csv")
write_pooled_results_csv(Geo_R_RSC_RND_results, "Path/To/Geo R_RSC RND.csv")

# Geometric RNT
write_pooled_results_csv(Geo_LA_RNT_results, "Path/To/Geo LA RNT.csv")
write_pooled_results_csv(Geo_RA_RNT_results, "Path/To/Geo RA RNT.csv")
write_pooled_results_csv(Geo_LP_RNT_results, "Path/To/Geo LP RNT.csv")
write_pooled_results_csv(Geo_RP_RNT_results, "Path/To/Geo RP RNT.csv")
write_pooled_results_csv(Geo_L_PHG_RNT_results, "Path/To/Geo L_PHG RNT.csv")
write_pooled_results_csv(Geo_R_PHG_RNT_results, "Path/To/Geo R_PHG RNT.csv")
write_pooled_results_csv(Geo_L_RSC_RNT_results, "Path/To/Geo L_RSC RNT.csv")
write_pooled_results_csv(Geo_R_RSC_RNT_results, "Path/To/Geo R_RSC RNT.csv")

# Landmark HNI
write_pooled_results_csv(Landmark_LA_HNI_results, "Path/To/Landmark LA HNI.csv")
write_pooled_results_csv(Landmark_RA_HNI_results, "Path/To/Landmark RA HNI.csv")
write_pooled_results_csv(Landmark_LP_HNI_results, "Path/To/Landmark LP HNI.csv")
write_pooled_results_csv(Landmark_RP_HNI_results, "Path/To/Landmark RP HNI.csv")
write_pooled_results_csv(Landmark_L_PHG_HNI_results, "Path/To/Landmark L_PHG HNI.csv")
write_pooled_results_csv(Landmark_R_PHG_HNI_results, "Path/To/Landmark R_PHG HNI.csv")
write_pooled_results_csv(Landmark_L_RSC_HNI_results, "Path/To/Landmark L_RSC HNI.csv")
write_pooled_results_csv(Landmark_R_RSC_HNI_results, "Path/To/Landmark R_RSC HNI.csv")

# Landmark HNT
write_pooled_results_csv(Landmark_LA_HNT_results, "Path/To/Landmark LA HNT.csv")
write_pooled_results_csv(Landmark_RA_HNT_results, "Path/To/Landmark RA HNT.csv")
write_pooled_results_csv(Landmark_LP_HNT_results, "Path/To/Landmark LP HNT.csv")
write_pooled_results_csv(Landmark_RP_HNT_results, "Path/To/Landmark RP HNT.csv")
write_pooled_results_csv(Landmark_L_PHG_HNT_results, "Path/To/Landmark L_PHG HNT.csv")
write_pooled_results_csv(Landmark_R_PHG_HNT_results, "Path/To/Landmark R_PHG HNT.csv")
write_pooled_results_csv(Landmark_L_RSC_HNT_results, "Path/To/Landmark L_RSC HNT.csv")
write_pooled_results_csv(Landmark_R_RSC_HNT_results, "Path/To/Landmark R_RSC HNT.csv")

# Landmark RNI
write_pooled_results_csv(Landmark_LA_RNI_results, "Path/To/Landmark LA RNI.csv")
write_pooled_results_csv(Landmark_RA_RNI_results, "Path/To/Landmark RA RNI.csv")
write_pooled_results_csv(Landmark_LP_RNI_results, "Path/To/Landmark LP RNI.csv")
write_pooled_results_csv(Landmark_RP_RNI_results, "Path/To/Landmark RP RNI.csv")
write_pooled_results_csv(Landmark_L_PHG_RNI_results, "Path/To/Landmark L_PHG RNI.csv")
write_pooled_results_csv(Landmark_R_PHG_RNI_results, "Path/To/Landmark R_PHG RNI.csv")
write_pooled_results_csv(Landmark_L_RSC_RNI_results, "Path/To/Landmark L_RSC RNI.csv")
write_pooled_results_csv(Landmark_R_RSC_RNI_results, "Path/To/Landmark R_RSC RNI.csv")

# Landmark RND
write_pooled_results_csv(Landmark_LA_RND_results, "Path/To/Landmark LA RND.csv")
write_pooled_results_csv(Landmark_RA_RND_results, "Path/To/Landmark RA RND.csv")
write_pooled_results_csv(Landmark_LP_RND_results, "Path/To/Landmark LP RND.csv")
write_pooled_results_csv(Landmark_RP_RND_results, "Path/To/Landmark RP RND.csv")
write_pooled_results_csv(Landmark_L_PHG_RND_results, "Path/To/Landmark L_PHG RND.csv")
write_pooled_results_csv(Landmark_R_PHG_RND_results, "Path/To/Landmark R_PHG RND.csv")
write_pooled_results_csv(Landmark_L_RSC_RND_results, "Path/To/Landmark L_RSC RND.csv")
write_pooled_results_csv(Landmark_R_RSC_RND_results, "Path/To/Landmark R_RSC RND.csv")

# Landmark RNT
write_pooled_results_csv(Landmark_LA_RNT_results, "Path/To/Landmark LA RNT.csv")
write_pooled_results_csv(Landmark_RA_RNT_results, "Path/To/Landmark RA RNT.csv")
write_pooled_results_csv(Landmark_LP_RNT_results, "Path/To/Landmark LP RNT.csv")
write_pooled_results_csv(Landmark_RP_RNT_results, "Path/To/Landmark RP RNT.csv")
write_pooled_results_csv(Landmark_L_PHG_RNT_results, "Path/To/Landmark L_PHG RNT.csv")
write_pooled_results_csv(Landmark_R_PHG_RNT_results, "Path/To/Landmark R_PHG RNT.csv")
write_pooled_results_csv(Landmark_L_RSC_RNT_results, "Path/To/Landmark L_RSC RNT.csv")
write_pooled_results_csv(Landmark_R_RSC_RNT_results, "Path/To/Landmark R_RSC RNT.csv")



