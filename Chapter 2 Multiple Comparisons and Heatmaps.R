library(grid) 
library(ggplot2)
library(scales)
library(dplyr)
library(tidyr)
library(stringr)
library(RColorBrewer)

# ---------------------------
# Collect Geo HNI results objects
# ---------------------------
Geo_HNI_results <- list(
  LA  = Geo_LA_HNI_results,
  RA  = Geo_RA_HNI_results,
  LP  = Geo_LP_HNI_results,
  RP  = Geo_RP_HNI_results,
  L_RSC = Geo_L_RSC_HNI_results,
  R_RSC = Geo_R_RSC_HNI_results,
  L_PHG = Geo_L_PHG_HNI_results,
  R_PHG = Geo_R_PHG_HNI_results
)

# Corresponding focal predictor names in each model
Geo_HNI_predictors <- c(
  LA = "LA_HNI",
  RA = "RA_HNI",
  LP = "LP_HNI",
  RP = "RP_HNI",
  L_RSC = "Left_RSC_HNI",
  R_RSC = "Right_RSC_HNI",
  L_PHG = "Left_PHG_HNI",
  R_PHG = "Right_PHG_HNI"
)

# ---------------------------
# Extract raw p-values
# ---------------------------
HNI_Geo_pvals <- sapply(names(Geo_HNI_results), function(nm) {
  tab <- Geo_HNI_results[[nm]]$Coefficients
  pred <- Geo_HNI_predictors[[nm]]
  tab[pred, "P(>|t|)"]
})

HNI_Geo_pvals

# FDR correction
HNI_Geo_pvals_FDR <- p.adjust(HNI_Geo_pvals, method = "fdr")
HNI_Geo_pvals_Bonf <- p.adjust(HNI_Geo_pvals, method = "bonferroni")


# ---------------------------
# Collect Geo HNT results objects
# ---------------------------
Geo_HNT_results <- list(
  LA  = Geo_LA_HNT_results,
  RA  = Geo_RA_HNT_results,
  LP  = Geo_LP_HNT_results,
  RP  = Geo_RP_HNT_results,
  L_RSC = Geo_L_RSC_HNT_results,
  R_RSC = Geo_R_RSC_HNT_results,
  L_PHG = Geo_L_PHG_HNT_results,
  R_PHG = Geo_R_PHG_HNT_results
)

# Corresponding focal predictor names in each model
Geo_HNT_predictors <- c(
  LA = "LA_HNT",
  RA = "RA_HNT",
  LP = "LP_HNT",
  RP = "RP_HNT",
  L_RSC = "Left_RSC_HNT",
  R_RSC = "Right_RSC_HNT",
  L_PHG = "Left_PHG_HNT",
  R_PHG = "Right_PHG_HNT"
)

# ---------------------------
# Extract raw p-values
# ---------------------------
HNT_Geo_pvals <- sapply(names(Geo_HNT_results), function(nm) {
  tab <- Geo_HNT_results[[nm]]$Coefficients
  pred <- Geo_HNT_predictors[[nm]]
  tab[pred, "P(>|t|)"]
})

HNT_Geo_pvals

# FDR correction
HNT_Geo_pvals_FDR <- p.adjust(HNT_Geo_pvals, method = "fdr")
HNT_Geo_pvals_Bonf <- p.adjust(HNT_Geo_pvals, method = "bonferroni")

# ---------------------------
# Collect Geo RND results objects
# ---------------------------
Geo_RND_results <- list(
  LA  = Geo_LA_RND_results,
  RA  = Geo_RA_RND_results,
  LP  = Geo_LP_RND_results,
  RP  = Geo_RP_RND_results,
  L_RSC = Geo_L_RSC_RND_results,
  R_RSC = Geo_R_RSC_RND_results,
  L_PHG = Geo_L_PHG_RND_results,
  R_PHG = Geo_R_PHG_RND_results
)

# Corresponding focal predictor names in each model
Geo_RND_predictors <- c(
  LA = "LA_RND",
  RA = "RA_RND",
  LP = "LP_RND",
  RP = "RP_RND",
  L_RSC = "Left_RSC_RND",
  R_RSC = "Right_RSC_RND",
  L_PHG = "Left_PHG_RND",
  R_PHG = "Right_PHG_RND"
)

# ---------------------------
# Extract raw p-values
# ---------------------------
RND_Geo_pvals <- sapply(names(Geo_RND_results), function(nm) {
  tab <- Geo_RND_results[[nm]]$Coefficients
  pred <- Geo_RND_predictors[[nm]]
  tab[pred, "P(>|t|)"]
})

RND_Geo_pvals

# FDR correction
RND_Geo_pvals_FDR <- p.adjust(RND_Geo_pvals, method = "fdr")
RND_Geo_pvals_Bonf <- p.adjust(RND_Geo_pvals, method = "bonferroni")

# ---------------------------
# Collect Geo RNI results objects
# ---------------------------
Geo_RNI_results <- list(
  LA  = Geo_LA_RNI_results,
  RA  = Geo_RA_RNI_results,
  LP  = Geo_LP_RNI_results,
  RP  = Geo_RP_RNI_results,
  L_RSC = Geo_L_RSC_RNI_results,
  R_RSC = Geo_R_RSC_RNI_results,
  L_PHG = Geo_L_PHG_RNI_results,
  R_PHG = Geo_R_PHG_RNI_results
)

# Corresponding focal predictor names in each model
Geo_RNI_predictors <- c(
  LA = "LA_RNI",
  RA = "RA_RNI",
  LP = "LP_RNI",
  RP = "RP_RNI",
  L_RSC = "Left_RSC_RNI",
  R_RSC = "Right_RSC_RNI",
  L_PHG = "Left_PHG_RNI",
  R_PHG = "Right_PHG_RNI"
)

# ---------------------------
# Extract raw p-values
# ---------------------------
RNI_Geo_pvals <- sapply(names(Geo_RNI_results), function(nm) {
  tab <- Geo_RNI_results[[nm]]$Coefficients
  pred <- Geo_RNI_predictors[[nm]]
  tab[pred, "P(>|t|)"]
})

RNI_Geo_pvals

# FDR correction
RNI_Geo_pvals_FDR <- p.adjust(RNI_Geo_pvals, method = "fdr")
RNI_Geo_pvals_Bonf <- p.adjust(RNI_Geo_pvals, method = "bonferroni")

# ---------------------------
# Collect Geo RNT results objects
# ---------------------------
Geo_RNT_results <- list(
  LA  = Geo_LA_RNT_results,
  RA  = Geo_RA_RNT_results,
  LP  = Geo_LP_RNT_results,
  RP  = Geo_RP_RNT_results,
  L_RSC = Geo_L_RSC_RNT_results,
  R_RSC = Geo_R_RSC_RNT_results,
  L_PHG = Geo_L_PHG_RNT_results,
  R_PHG = Geo_R_PHG_RNT_results
)

# Corresponding focal predictor names in each model
Geo_RNT_predictors <- c(
  LA = "LA_RNT",
  RA = "RA_RNT",
  LP = "LP_RNT",
  RP = "RP_RNT",
  L_RSC = "Left_RSC_RNT",
  R_RSC = "Right_RSC_RNT",
  L_PHG = "Left_PHG_RNT",
  R_PHG = "Right_PHG_RNT"
)

# ---------------------------
# Extract raw p-values
# ---------------------------
RNT_Geo_pvals <- sapply(names(Geo_RNT_results), function(nm) {
  tab <- Geo_RNT_results[[nm]]$Coefficients
  pred <- Geo_RNT_predictors[[nm]]
  tab[pred, "P(>|t|)"]
})

RNT_Geo_pvals

# FDR correction
RNT_Geo_pvals_FDR <- p.adjust(RNT_Geo_pvals, method = "fdr")
RNT_Geo_pvals_Bonf <- p.adjust(RNT_Geo_pvals, method = "bonferroni")

# ---------------------------
# Build Geo HNI heatmap table
# ---------------------------
Geo_heat_HNI <- tibble(
  ROI = names(Geo_HNI_results),
  Predictor = Geo_HNI_predictors[names(Geo_HNI_results)],
  Beta = sapply(names(Geo_HNI_results), function(nm) {
    tab <- Geo_HNI_results[[nm]]$Coefficients
    pred <- Geo_HNI_predictors[[nm]]
    tab[pred, "Estimate"]
  }),
  p_bonf = HNI_Geo_pvals[names(Geo_HNI_results)],
  Family = "HNI"
)

# ---------------------------
# Build Geo HNT heatmap table
# ---------------------------
Geo_heat_HNT <- tibble(
  ROI = names(Geo_HNT_results),
  Predictor = Geo_HNT_predictors[names(Geo_HNT_results)],
  Beta = sapply(names(Geo_HNT_results), function(nm) {
    tab <- Geo_HNT_results[[nm]]$Coefficients
    pred <- Geo_HNT_predictors[[nm]]
    tab[pred, "Estimate"]
  }),
  p_bonf = HNT_Geo_pvals[names(Geo_HNT_results)],
  Family = "HNT"
)

# ---------------------------
# Build Geo RND heatmap table
# ---------------------------
Geo_heat_RND <- tibble(
  ROI = names(Geo_RND_results),
  Predictor = Geo_RND_predictors[names(Geo_RND_results)],
  Beta = sapply(names(Geo_RND_results), function(nm) {
    tab <- Geo_RND_results[[nm]]$Coefficients
    pred <- Geo_RND_predictors[[nm]]
    tab[pred, "Estimate"]
  }),
  p_bonf = RND_Geo_pvals[names(Geo_RND_results)],
  Family = "RND"
)

# ---------------------------
# Build Geo RNI heatmap table
# ---------------------------
Geo_heat_RNI <- tibble(
  ROI = names(Geo_RNI_results),
  Predictor = Geo_RNI_predictors[names(Geo_RNI_results)],
  Beta = sapply(names(Geo_RNI_results), function(nm) {
    tab <- Geo_RNI_results[[nm]]$Coefficients
    pred <- Geo_RNI_predictors[[nm]]
    tab[pred, "Estimate"]
  }),
  p_bonf = RNI_Geo_pvals[names(Geo_RNI_results)],
  Family = "RNI"
)

# ---------------------------
# Build Geo RNT heatmap table
# ---------------------------
Geo_heat_RNT <- tibble(
  ROI = names(Geo_RNT_results),
  Predictor = Geo_RNT_predictors[names(Geo_RNT_results)],
  Beta = sapply(names(Geo_RNT_results), function(nm) {
    tab <- Geo_RNT_results[[nm]]$Coefficients
    pred <- Geo_RNT_predictors[[nm]]
    tab[pred, "Estimate"]
  }),
  p_bonf = RNT_Geo_pvals[names(Geo_RNT_results)],
  Family = "RNT"
)

# ---------------------------
# Combine
# ---------------------------
Geo_heat_all <- bind_rows(Geo_heat_HNT, Geo_heat_RND, Geo_heat_RNI,
                          Geo_heat_RNT)
# ---------------------------
# Pretty ROI labels
# ---------------------------
# ---------------------------
# Assign full ROI names and set top-to-bottom order
# ---------------------------
Geo_roi_labels <- c(
  LA     = "Left aHPC",
  RA     = "Right aHPC",
  LP     = "Left pHPC",
  RP     = "Right pHPC",
  L_RSC  = "Left RSC",
  R_RSC  = "Right RSC",
  L_PHG  = "Left PHG",
  R_PHG  = "Right PHG"
)

Geo_heat_all$Geo_ROI_label <- factor(
  Geo_roi_labels[as.character(Geo_heat_all$ROI)],
  levels = rev(c(
    "Left aHPC",
    "Right aHPC",
    "Left pHPC",
    "Right pHPC",
    "Left RSC",
    "Right RSC",
    "Left PHG",
    "Right PHG"
  ))
)


# ---------------------------
# Plot
# ---------------------------
# Create discrete bins for p-values
Geo_heat_all$p_bin <- cut(
  Geo_heat_all$p_bonf,
  breaks = c(-Inf, .001, 0.01, 0.05, 0.10, Inf),
  labels = c("≤ 0.001", "0.001-0.01", "0.01–0.05", "0.05–0.10", "> 0.10")
)

# Plot using discrete fill scale
Geo_Heatmap <- ggplot(Geo_heat_all, aes(x = Family, y = Geo_ROI_label, fill = p_bin)) +
  geom_tile(color = "black", linewidth = 0.6) +
  geom_text(aes(label = sprintf("%.2f", Beta)),
            size = 4,
            family = "Times New Roman",
            fontface = "bold") +
  scale_fill_manual(
    values = c("≤ 0.001" = "#feebe2",   
               "0.001-0.01" = "#fcc5c0",
               "0.01–0.05" = "#fa9fb5", 
               "0.05–0.10" = "#f768a1", 
               "> 0.10" = "#dd3497"),   
    name = "p values"
  ) +
  labs(
    x = "",
    y = "",
    title = "Geometric Strategy — RSI Effects"
  ) +
  theme_minimal(base_size = 14, base_family = "Times New Roman") +
  theme(
    panel.grid = element_blank(),
    axis.text = element_text(size = 14),
    axis.title = element_text(size = 14),
    plot.title = element_text(size = 14, face = "bold"),
    legend.title = element_text(size = 14),
    legend.text = element_text(size = 12)
  )


# ---------------------------
# Collect Landmark HNI results objects
# ---------------------------
Landmark_HNI_results <- list(
  LA  = Landmark_LA_HNI_results,
  RA  = Landmark_RA_HNI_results,
  LP  = Landmark_LP_HNI_results,
  RP  = Landmark_RP_HNI_results,
  L_RSC = Landmark_L_RSC_HNI_results,
  R_RSC = Landmark_R_RSC_HNI_results,
  L_PHG = Landmark_L_PHG_HNI_results,
  R_PHG = Landmark_R_PHG_HNI_results
)

# Corresponding focal predictor names in each model
Landmark_HNI_predictors <- c(
  LA = "LA_HNI",
  RA = "RA_HNI",
  LP = "LP_HNI",
  RP = "RP_HNI",
  L_RSC = "Left_RSC_HNI",
  R_RSC = "Right_RSC_HNI",
  L_PHG = "Left_PHG_HNI",
  R_PHG = "Right_PHG_HNI"
)

# ---------------------------
# Extract raw p-values
# ---------------------------
HNI_Landmark_pvals <- sapply(names(Landmark_HNI_results), function(nm) {
  tab <- Landmark_HNI_results[[nm]]$Coefficients
  pred <- Landmark_HNI_predictors[[nm]]
  tab[pred, "P(>|t|)"]
})

HNI_Landmark_pvals

# FDR correction
HNI_Landmark_pvals_FDR <- p.adjust(HNI_Landmark_pvals, method = "fdr")
HNI_Landmark_pvals_Bonf <- p.adjust(HNI_Landmark_pvals, method = "bonferroni")


# ---------------------------
# Collect Landmark HNT results objects
# ---------------------------
Landmark_HNT_results <- list(
  LA  = Landmark_LA_HNT_results,
  RA  = Landmark_RA_HNT_results,
  LP  = Landmark_LP_HNT_results,
  RP  = Landmark_RP_HNT_results,
  L_RSC = Landmark_L_RSC_HNT_results,
  R_RSC = Landmark_R_RSC_HNT_results,
  L_PHG = Landmark_L_PHG_HNT_results,
  R_PHG = Landmark_R_PHG_HNT_results
)

# Corresponding focal predictor names in each model
Landmark_HNT_predictors <- c(
  LA = "LA_HNT",
  RA = "RA_HNT",
  LP = "LP_HNT",
  RP = "RP_HNT",
  L_RSC = "Left_RSC_HNT",
  R_RSC = "Right_RSC_HNT",
  L_PHG = "Left_PHG_HNT",
  R_PHG = "Right_PHG_HNT"
)

# ---------------------------
# Extract raw p-values
# ---------------------------
HNT_Landmark_pvals <- sapply(names(Landmark_HNT_results), function(nm) {
  tab <- Landmark_HNT_results[[nm]]$Coefficients
  pred <- Landmark_HNT_predictors[[nm]]
  tab[pred, "P(>|t|)"]
})

HNT_Landmark_pvals

# FDR correction
HNT_Landmark_pvals_FDR <- p.adjust(HNT_Landmark_pvals, method = "fdr")
HNT_Landmark_pvals_Bonf <- p.adjust(HNT_Landmark_pvals, method = "bonferroni")

# ---------------------------
# Collect Landmark RND results objects
# ---------------------------
Landmark_RND_results <- list(
  LA  = Landmark_LA_RND_results,
  RA  = Landmark_RA_RND_results,
  LP  = Landmark_LP_RND_results,
  RP  = Landmark_RP_RND_results,
  L_RSC = Landmark_L_RSC_RND_results,
  R_RSC = Landmark_R_RSC_RND_results,
  L_PHG = Landmark_L_PHG_RND_results,
  R_PHG = Landmark_R_PHG_RND_results
)

# Corresponding focal predictor names in each model
Landmark_RND_predictors <- c(
  LA = "LA_RND",
  RA = "RA_RND",
  LP = "LP_RND",
  RP = "RP_RND",
  L_RSC = "Left_RSC_RND",
  R_RSC = "Right_RSC_RND",
  L_PHG = "Left_PHG_RND",
  R_PHG = "Right_PHG_RND"
)

# ---------------------------
# Extract raw p-values
# ---------------------------
RND_Landmark_pvals <- sapply(names(Landmark_RND_results), function(nm) {
  tab <- Landmark_RND_results[[nm]]$Coefficients
  pred <- Landmark_RND_predictors[[nm]]
  tab[pred, "P(>|t|)"]
})

RND_Landmark_pvals

# FDR correction
RND_Landmark_pvals_FDR <- p.adjust(RND_Landmark_pvals, method = "fdr")
RND_Landmark_pvals_Bonf <- p.adjust(RND_Landmark_pvals, method = "bonferroni")

# ---------------------------
# Collect Landmark RNI results objects
# ---------------------------
Landmark_RNI_results <- list(
  LA  = Landmark_LA_RNI_results,
  RA  = Landmark_RA_RNI_results,
  LP  = Landmark_LP_RNI_results,
  RP  = Landmark_RP_RNI_results,
  L_RSC = Landmark_L_RSC_RNI_results,
  R_RSC = Landmark_R_RSC_RNI_results,
  L_PHG = Landmark_L_PHG_RNI_results,
  R_PHG = Landmark_R_PHG_RNI_results
)

# Corresponding focal predictor names in each model
Landmark_RNI_predictors <- c(
  LA = "LA_RNI",
  RA = "RA_RNI",
  LP = "LP_RNI",
  RP = "RP_RNI",
  L_RSC = "Left_RSC_RNI",
  R_RSC = "Right_RSC_RNI",
  L_PHG = "Left_PHG_RNI",
  R_PHG = "Right_PHG_RNI"
)

# ---------------------------
# Extract raw p-values
# ---------------------------
RNI_Landmark_pvals <- sapply(names(Landmark_RNI_results), function(nm) {
  tab <- Landmark_RNI_results[[nm]]$Coefficients
  pred <- Landmark_RNI_predictors[[nm]]
  tab[pred, "P(>|t|)"]
})

RNI_Landmark_pvals

# FDR correction
RNI_Landmark_pvals_FDR <- p.adjust(RNI_Landmark_pvals, method = "fdr")
RNI_Landmark_pvals_Bonf <- p.adjust(RNI_Landmark_pvals, method = "bonferroni")

# ---------------------------
# Collect Landmark RNT results objects
# ---------------------------
Landmark_RNT_results <- list(
  LA  = Landmark_LA_RNT_results,
  RA  = Landmark_RA_RNT_results,
  LP  = Landmark_LP_RNT_results,
  RP  = Landmark_RP_RNT_results,
  L_RSC = Landmark_L_RSC_RNT_results,
  R_RSC = Landmark_R_RSC_RNT_results,
  L_PHG = Landmark_L_PHG_RNT_results,
  R_PHG = Landmark_R_PHG_RNT_results
)

# Corresponding focal predictor names in each model
Landmark_RNT_predictors <- c(
  LA = "LA_RNT",
  RA = "RA_RNT",
  LP = "LP_RNT",
  RP = "RP_RNT",
  L_RSC = "Left_RSC_RNT",
  R_RSC = "Right_RSC_RNT",
  L_PHG = "Left_PHG_RNT",
  R_PHG = "Right_PHG_RNT"
)

# ---------------------------
# Extract raw p-values
# ---------------------------
RNT_Landmark_pvals <- sapply(names(Landmark_RNT_results), function(nm) {
  tab <- Landmark_RNT_results[[nm]]$Coefficients
  pred <- Landmark_RNT_predictors[[nm]]
  tab[pred, "P(>|t|)"]
})

RNT_Landmark_pvals

# FDR correction
RNT_Landmark_pvals_FDR <- p.adjust(RNT_Landmark_pvals, method = "fdr")
RNT_Landmark_pvals_Bonf <- p.adjust(RNT_Landmark_pvals, method = "bonferroni")

# ---------------------------
# Build Landmark HNI heatmap table
# ---------------------------
Landmark_heat_HNI <- tibble(
  ROI = names(Landmark_HNI_results),
  Predictor = Landmark_HNI_predictors[names(Landmark_HNI_results)],
  Beta = sapply(names(Landmark_HNI_results), function(nm) {
    tab <- Landmark_HNI_results[[nm]]$Coefficients
    pred <- Landmark_HNI_predictors[[nm]]
    tab[pred, "Estimate"]
  }),
  p_bonf = HNI_Landmark_pvals[names(Landmark_HNI_results)],
  Family = "HNI"
)

# ---------------------------
# Build Landmark HNT heatmap table
# ---------------------------
Landmark_heat_HNT <- tibble(
  ROI = names(Landmark_HNT_results),
  Predictor = Landmark_HNT_predictors[names(Landmark_HNT_results)],
  Beta = sapply(names(Landmark_HNT_results), function(nm) {
    tab <- Landmark_HNT_results[[nm]]$Coefficients
    pred <- Landmark_HNT_predictors[[nm]]
    tab[pred, "Estimate"]
  }),
  p_bonf = HNT_Landmark_pvals[names(Landmark_HNT_results)],
  Family = "HNT"
)

# ---------------------------
# Build Landmark RND heatmap table
# ---------------------------
Landmark_heat_RND <- tibble(
  ROI = names(Landmark_RND_results),
  Predictor = Landmark_RND_predictors[names(Landmark_RND_results)],
  Beta = sapply(names(Landmark_RND_results), function(nm) {
    tab <- Landmark_RND_results[[nm]]$Coefficients
    pred <- Landmark_RND_predictors[[nm]]
    tab[pred, "Estimate"]
  }),
  p_bonf = RND_Landmark_pvals[names(Landmark_RND_results)],
  Family = "RND"
)

# ---------------------------
# Build Landmark RNI heatmap table
# ---------------------------
Landmark_heat_RNI <- tibble(
  ROI = names(Landmark_RNI_results),
  Predictor = Landmark_RNI_predictors[names(Landmark_RNI_results)],
  Beta = sapply(names(Landmark_RNI_results), function(nm) {
    tab <- Landmark_RNI_results[[nm]]$Coefficients
    pred <- Landmark_RNI_predictors[[nm]]
    tab[pred, "Estimate"]
  }),
  p_bonf = RNI_Landmark_pvals[names(Landmark_RNI_results)],
  Family = "RNI"
)

# ---------------------------
# Build Landmark RNT heatmap table
# ---------------------------
Landmark_heat_RNT <- tibble(
  ROI = names(Landmark_RNT_results),
  Predictor = Landmark_RNT_predictors[names(Landmark_RNT_results)],
  Beta = sapply(names(Landmark_RNT_results), function(nm) {
    tab <- Landmark_RNT_results[[nm]]$Coefficients
    pred <- Landmark_RNT_predictors[[nm]]
    tab[pred, "Estimate"]
  }),
  p_bonf = RNT_Landmark_pvals[names(Landmark_RNT_results)],
  Family = "RNT"
)

# ---------------------------
# Combine
# ---------------------------
Landmark_heat_all <- bind_rows(Landmark_heat_HNT, Landmark_heat_RND, Landmark_heat_RNI,
                               Landmark_heat_RNT)
# ---------------------------
# Pretty ROI labels
# ---------------------------
# ---------------------------
# Assign full ROI names and set top-to-bottom order
# ---------------------------
Landmark_roi_labels <- c(
  LA     = "Left aHPC",
  RA     = "Right aHPC",
  LP     = "Left pHPC",
  RP     = "Right pHPC",
  L_RSC  = "Left RSC",
  R_RSC  = "Right RSC",
  L_PHG  = "Left PHG",
  R_PHG  = "Right PHG"
)

Landmark_heat_all$Landmark_ROI_label <- factor(
  Landmark_roi_labels[as.character(Landmark_heat_all$ROI)],
  levels = rev(c(
    "Left aHPC",
    "Right aHPC",
    "Left pHPC",
    "Right pHPC",
    "Left RSC",
    "Right RSC",
    "Left PHG",
    "Right PHG"
  ))
)


# ---------------------------
# Plot
# ---------------------------
# Create discrete bins for p-values
Landmark_heat_all$p_bin <- cut(
  Landmark_heat_all$p_bonf,
  breaks = c(-Inf, .001, 0.01, 0.05, 0.10, Inf),
  labels = c("≤ 0.001", "0.001-0.01", "0.01–0.05", "0.05–0.10", "> 0.10")
)

# Plot using discrete fill scale
Landmark_Heatmap <- ggplot(Landmark_heat_all, aes(x = Family, y = Landmark_ROI_label, fill = p_bin)) +
  geom_tile(color = "black", linewidth = 0.6) +
  geom_text(aes(label = sprintf("%.2f", Beta)),
            size = 4,
            family = "Times New Roman",
            fontface = "bold") +
  scale_fill_manual(
    values = c("≤ 0.001" = "#f0f9e8",   
               "0.001-0.01" = "#bae4bc",
               "0.01–0.05" = "#ffffd4", 
               "0.05–0.10" = "#fee391", 
               "> 0.10" = "#fe9929"),   
    name = "p values"
  ) +
  labs(
    x = "",
    y = "",
    title = "Landmark Strategy — RSI Effects"
  ) +
  theme_minimal(base_size = 14, base_family = "Times New Roman") +
  theme(
    panel.grid = element_blank(),
    axis.text = element_text(size = 14),
    axis.title = element_text(size = 14),
    plot.title = element_text(size = 14, face = "bold"),
    legend.title = element_text(size = 14),
    legend.text = element_text(size = 12)
  )