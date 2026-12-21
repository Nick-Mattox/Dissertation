library(MASS)

# Data Prep ---------------------------------------------------------------
# Loading in original dataset
RSI_Listwise <- read.csv("Path/To/GM RSI Scaled.csv")

# Subsetting out missing data 
Listwise_dat <- subset(RSI_Listwise, Reorientation_Total_Trials == 8 &
                          !is.na(LA_FNT) & !is.na(Left_RSC_FNT))

Listwise_n <- nrow(Listwise_dat) # 83



# Converting strategy variables and sex to factors
Listwise_dat$Geometric_Strategy_Four_Levels <- factor(
  ifelse(Listwise_dat$Geometric_Strategy %in% c(3, 4, 5), 5, 
         Listwise_dat$Geometric_Strategy),
  ordered = TRUE
)

str(Listwise_dat$Geometric_Strategy_Four_Levels) # ordinal factor w/ 4 levels

Listwise_dat$Featural_Strategy_5_Levels <- factor(
  ifelse(Listwise_dat$Featural_Strategy %in% c(2, 3), 3,
         ifelse(Listwise_dat$Featural_Strategy %in% c(7, 8), 8,
                Listwise_dat$Featural_Strategy)),
  ordered = TRUE
)

str(Listwise_dat$Featural_Strategy_5_Levels) # ordinal factor w/ 5 levels

Listwise_dat$Child_Gender <- factor(Listwise_dat$Child_Gender, levels = c(0,1))

str(Listwise_dat$Child_Gender) # factor w/ 2 levels

# When using the MASS package, the model summaries don't have p-values. This function calculates
# the p-values and puts everything into one table. Output is the same as if you use
# the clm function from the ordinal package, but I didn't know that at the time. 

get_polr_table <- function(model, digits_coef = 2, digits_p = 3, conf_level = 0.95) {
  
  # Extract summary table
  S <- coef(summary(model))
  
  # Calculate p-values
  p <- 2 * pnorm(abs(S[, "t value"]), lower.tail = FALSE)
  
  # Get confidence intervals
  ci <- confint.default(model, level = conf_level)
  ci <- round(ci, digits_coef)
  
  # Combine into table (keep numeric CI columns first)
  tbl <- cbind(S, "p value" = p,
               "CI lower" = ci[, 1],
               "CI upper" = ci[, 2])
  
  tbl <- as.data.frame(tbl)
  
  # Round numeric columns
  tbl$Value <- round(tbl$Value, digits_coef)
  tbl$`Std. Error` <- round(tbl$`Std. Error`, digits_coef)
  tbl$`t value` <- round(tbl$`t value`, digits_coef)
  tbl$`p value` <- round(tbl$`p value`, digits_p)
  
  # Format CI as [lower, upper]
  tbl$`95% CI` <- paste0("[", tbl$`CI lower`, ", ", tbl$`CI upper`, "]")
  
  # Drop the separate CI columns
  tbl$`CI lower` <- NULL
  tbl$`CI upper` <- NULL
  
  return(tbl)
}

# Running LA Geometric Models ------------------------------------------------
# LA FNT
Geo_LA_FNT <- polr(Geometric_Strategy_Four_Levels ~ LA_FNT + Age_Months + Mean_FD +
                     Child_Gender + Parent_Ed_Cont,
                   data = Listwise_dat,
                   method = "probit",
                   Hess = TRUE)

summary(Geo_LA_FNT)

Geo_LA_FNT_table <- get_polr_table(Geo_LA_FNT)
# Significant effects: None

# LA HND
Geo_LA_HND <- polr(Geometric_Strategy_Four_Levels ~ LA_HND + Age_Months + Mean_FD +
                     Child_Gender + Parent_Ed_Cont,
                   data = Listwise_dat,
                   method = "probit",
                   Hess = TRUE)

summary(Geo_LA_HND)

Geo_LA_HND_table <- get_polr_table(Geo_LA_HND)
# Significant effects: HND

# LA HNI
Geo_LA_HNI <- polr(Geometric_Strategy_Four_Levels ~ LA_HNI + Age_Months + Mean_FD +
                     Child_Gender + Parent_Ed_Cont,
                   data = Listwise_dat,
                   method = "probit",
                   Hess = TRUE)

summary(Geo_LA_HNI)

Geo_LA_HNI_table <- get_polr_table(Geo_LA_HNI)
# Significant effects: HNI


# LA HNT
Geo_LA_HNT <- polr(Geometric_Strategy_Four_Levels ~ LA_HNT + Age_Months + Mean_FD +
                     Child_Gender + Parent_Ed_Cont,
                   data = Listwise_dat,
                   method = "probit",
                   Hess = TRUE)

summary(Geo_LA_HNT)

Geo_LA_HNT_table <- get_polr_table(Geo_LA_HNT)
# Significant effects: HNT

# LA RND
Geo_LA_RND <- polr(Geometric_Strategy_Four_Levels ~ LA_RND + Age_Months + Mean_FD +
                     Child_Gender + Parent_Ed_Cont,
                   data = Listwise_dat,
                   method = "probit",
                   Hess = TRUE)

summary(Geo_LA_RND)

Geo_LA_RND_table <- get_polr_table(Geo_LA_RND)
# Significant effects: RND


# LA RNI
Geo_LA_RNI <- polr(Geometric_Strategy_Four_Levels ~ LA_RNI + Age_Months + Mean_FD +
                     Child_Gender + Parent_Ed_Cont,
                   data = Listwise_dat,
                   method = "probit",
                   Hess = TRUE)

summary(Geo_LA_RNI)

Geo_LA_RNI_table <- get_polr_table(Geo_LA_RNI)
# Significant effects: None


# LA RNT
Geo_LA_RNT <- polr(Geometric_Strategy_Four_Levels ~ LA_RNT + Age_Months + Mean_FD +
                     Child_Gender + Parent_Ed_Cont,
                   data = Listwise_dat,
                   method = "probit",
                   Hess = TRUE)

summary(Geo_LA_RNT)

Geo_LA_RNT_table <- get_polr_table(Geo_LA_RNT)
# Significant effects: None

# Running RA Geometric Models ------------------------------------------------
# RA FNT
Geo_RA_FNT <- polr(Geometric_Strategy_Four_Levels ~ RA_FNT + Age_Months + Mean_FD +
                     Child_Gender + Parent_Ed_Cont,
                   data = Listwise_dat,
                   method = "probit",
                   Hess = TRUE)

summary(Geo_RA_FNT)

Geo_RA_FNT_table <- get_polr_table(Geo_RA_FNT)
# Significant effects: FNT

# RA HND
Geo_RA_HND <- polr(Geometric_Strategy_Four_Levels ~ RA_HND + Age_Months + Mean_FD +
                     Child_Gender + Parent_Ed_Cont,
                   data = Listwise_dat,
                   method = "probit",
                   Hess = TRUE)

summary(Geo_RA_HND)

Geo_RA_HND_table <- get_polr_table(Geo_RA_HND)
# Significant effects: None

# RA HNI
Geo_RA_HNI <- polr(Geometric_Strategy_Four_Levels ~ RA_HNI + Age_Months + Mean_FD +
                     Child_Gender + Parent_Ed_Cont,
                   data = Listwise_dat,
                   method = "probit",
                   Hess = TRUE)

summary(Geo_RA_HNI)

Geo_RA_HNI_table <- get_polr_table(Geo_RA_HNI)
# Significant effects: HNI


# RA HNT
Geo_RA_HNT <- polr(Geometric_Strategy_Four_Levels ~ RA_HNT + Age_Months + Mean_FD +
                     Child_Gender + Parent_Ed_Cont,
                   data = Listwise_dat,
                   method = "probit",
                   Hess = TRUE)

summary(Geo_RA_HNT)

Geo_RA_HNT_table <- get_polr_table(Geo_RA_HNT)
# Significant effects: HNT

# RA RND
Geo_RA_RND <- polr(Geometric_Strategy_Four_Levels ~ RA_RND + Age_Months + Mean_FD +
                     Child_Gender + Parent_Ed_Cont,
                   data = Listwise_dat,
                   method = "probit",
                   Hess = TRUE)

summary(Geo_RA_RND)

Geo_RA_RND_table <- get_polr_table(Geo_RA_RND)
# Significant effects: RND


# RA RNI
Geo_RA_RNI <- polr(Geometric_Strategy_Four_Levels ~ RA_RNI + Age_Months + Mean_FD +
                     Child_Gender + Parent_Ed_Cont,
                   data = Listwise_dat,
                   method = "probit",
                   Hess = TRUE)

summary(Geo_RA_RNI)

Geo_RA_RNI_table <- get_polr_table(Geo_RA_RNI)
# Significant effects: None


# RA RNT
Geo_RA_RNT <- polr(Geometric_Strategy_Four_Levels ~ RA_RNT + Age_Months + Mean_FD +
                     Child_Gender + Parent_Ed_Cont,
                   data = Listwise_dat,
                   method = "probit",
                   Hess = TRUE)

summary(Geo_RA_RNT)

Geo_RA_RNT_table <- get_polr_table(Geo_RA_RNT)
# Significant effects: None

# Running LP Geometric Models ------------------------------------------------
# LP FNT
Geo_LP_FNT <- polr(Geometric_Strategy_Four_Levels ~ LP_FNT + Age_Months + Mean_FD +
                     Child_Gender + Parent_Ed_Cont,
                   data = Listwise_dat,
                   method = "probit",
                   Hess = TRUE)

summary(Geo_LP_FNT)

Geo_LP_FNT_table <- get_polr_table(Geo_LP_FNT)
# Significant effects: FNT

# LP HND
Geo_LP_HND <- polr(Geometric_Strategy_Four_Levels ~ LP_HND + Age_Months + Mean_FD +
                     Child_Gender + Parent_Ed_Cont,
                   data = Listwise_dat,
                   method = "probit",
                   Hess = TRUE)

summary(Geo_LP_HND)

Geo_LP_HND_table <- get_polr_table(Geo_LP_HND)
# Significant effects: None

# LP HNI
Geo_LP_HNI <- polr(Geometric_Strategy_Four_Levels ~ LP_HNI + Age_Months + Mean_FD +
                     Child_Gender + Parent_Ed_Cont,
                   data = Listwise_dat,
                   method = "probit",
                   Hess = TRUE)

summary(Geo_LP_HNI)

Geo_LP_HNI_table <- get_polr_table(Geo_LP_HNI)
# Significant effects: HNI


# LP HNT
Geo_LP_HNT <- polr(Geometric_Strategy_Four_Levels ~ LP_HNT + Age_Months + Mean_FD +
                     Child_Gender + Parent_Ed_Cont,
                   data = Listwise_dat,
                   method = "probit",
                   Hess = TRUE)

summary(Geo_LP_HNT)

Geo_LP_HNT_table <- get_polr_table(Geo_LP_HNT)
# Significant effects: HNT

# LP RND
Geo_LP_RND <- polr(Geometric_Strategy_Four_Levels ~ LP_RND + Age_Months + Mean_FD +
                     Child_Gender + Parent_Ed_Cont,
                   data = Listwise_dat,
                   method = "probit",
                   Hess = TRUE)

summary(Geo_LP_RND)

Geo_LP_RND_table <- get_polr_table(Geo_LP_RND)
# Significant effects: RND


# LP RNI
Geo_LP_RNI <- polr(Geometric_Strategy_Four_Levels ~ LP_RNI + Age_Months + Mean_FD +
                     Child_Gender + Parent_Ed_Cont,
                   data = Listwise_dat,
                   method = "probit",
                   Hess = TRUE)

summary(Geo_LP_RNI)

Geo_LP_RNI_table <- get_polr_table(Geo_LP_RNI)
# Significant effects: RNI


# LP RNT
Geo_LP_RNT <- polr(Geometric_Strategy_Four_Levels ~ LP_RNT + Age_Months + Mean_FD +
                     Child_Gender + Parent_Ed_Cont,
                   data = Listwise_dat,
                   method = "probit",
                   Hess = TRUE)

summary(Geo_LP_RNT)

Geo_LP_RNT_table <- get_polr_table(Geo_LP_RNT)
# Significant effects: None

# Running RP Geometric Models ------------------------------------------------
# RP FNT
Geo_RP_FNT <- polr(Geometric_Strategy_Four_Levels ~ RP_FNT + Age_Months + Mean_FD +
                     Child_Gender + Parent_Ed_Cont,
                   data = Listwise_dat,
                   method = "probit",
                   Hess = TRUE)

summary(Geo_RP_FNT)

Geo_RP_FNT_table <- get_polr_table(Geo_RP_FNT)
# Significant effects: None

# RP HND
Geo_RP_HND <- polr(Geometric_Strategy_Four_Levels ~ RP_HND + Age_Months + Mean_FD +
                     Child_Gender + Parent_Ed_Cont,
                   data = Listwise_dat,
                   method = "probit",
                   Hess = TRUE)

summary(Geo_RP_HND)

Geo_RP_HND_table <- get_polr_table(Geo_RP_HND)
# Significant effects: None

# RP HNI
Geo_RP_HNI <- polr(Geometric_Strategy_Four_Levels ~ RP_HNI + Age_Months + Mean_FD +
                     Child_Gender + Parent_Ed_Cont,
                   data = Listwise_dat,
                   method = "probit",
                   Hess = TRUE)

summary(Geo_RP_HNI)

Geo_RP_HNI_table <- get_polr_table(Geo_RP_HNI)
# Significant effects: HNI


# RP HNT
Geo_RP_HNT <- polr(Geometric_Strategy_Four_Levels ~ RP_HNT + Age_Months + Mean_FD +
                     Child_Gender + Parent_Ed_Cont,
                   data = Listwise_dat,
                   method = "probit",
                   Hess = TRUE)

summary(Geo_RP_HNT)

Geo_RP_HNT_table <- get_polr_table(Geo_RP_HNT)
# Significant effects: HNT

# RP RND
Geo_RP_RND <- polr(Geometric_Strategy_Four_Levels ~ RP_RND + Age_Months + Mean_FD +
                     Child_Gender + Parent_Ed_Cont,
                   data = Listwise_dat,
                   method = "probit",
                   Hess = TRUE)

summary(Geo_RP_RND)

Geo_RP_RND_table <- get_polr_table(Geo_RP_RND)
# Significant effects: None


# RP RNI
Geo_RP_RNI <- polr(Geometric_Strategy_Four_Levels ~ RP_RNI + Age_Months + Mean_FD +
                     Child_Gender + Parent_Ed_Cont,
                   data = Listwise_dat,
                   method = "probit",
                   Hess = TRUE)

summary(Geo_RP_RNI)

Geo_RP_RNI_table <- get_polr_table(Geo_RP_RNI)
# Significant effects: RNI


# RP RNT
Geo_RP_RNT <- polr(Geometric_Strategy_Four_Levels ~ RP_RNT + Age_Months + Mean_FD +
                     Child_Gender + Parent_Ed_Cont,
                   data = Listwise_dat,
                   method = "probit",
                   Hess = TRUE)

summary(Geo_RP_RNT)

Geo_RP_RNT_table <- get_polr_table(Geo_RP_RNT)
# Significant effects: None

# Running Left RSC Geometric Models ------------------------------------------------
# Left RSC FNT
Geo_Left_RSC_FNT <- polr(Geometric_Strategy_Four_Levels ~ Left_RSC_FNT + Age_Months + Mean_FD +
                           Child_Gender + Parent_Ed_Cont,
                         data = Listwise_dat,
                         method = "probit",
                         Hess = TRUE)

summary(Geo_Left_RSC_FNT)

Geo_Left_RSC_FNT_table <- get_polr_table(Geo_Left_RSC_FNT)
# Significant effects: FNT

# Left RSC HND
Geo_Left_RSC_HND <- polr(Geometric_Strategy_Four_Levels ~ Left_RSC_HND + Age_Months + Mean_FD +
                           Child_Gender + Parent_Ed_Cont,
                         data = Listwise_dat,
                         method = "probit",
                         Hess = TRUE)

summary(Geo_Left_RSC_HND)

Geo_Left_RSC_HND_table <- get_polr_table(Geo_Left_RSC_HND)
# Significant effects: None

# Left RSC HNI
Geo_Left_RSC_HNI <- polr(Geometric_Strategy_Four_Levels ~ Left_RSC_HNI + Age_Months + Mean_FD +
                           Child_Gender + Parent_Ed_Cont,
                         data = Listwise_dat,
                         method = "probit",
                         Hess = TRUE)

summary(Geo_Left_RSC_HNI)

Geo_Left_RSC_HNI_table <- get_polr_table(Geo_Left_RSC_HNI)
# Significant effects: HNI


# Left RSC HNT
Geo_Left_RSC_HNT <- polr(Geometric_Strategy_Four_Levels ~ Left_RSC_HNT + Age_Months + Mean_FD +
                           Child_Gender + Parent_Ed_Cont,
                         data = Listwise_dat,
                         method = "probit",
                         Hess = TRUE)

summary(Geo_Left_RSC_HNT)

Geo_Left_RSC_HNT_table <- get_polr_table(Geo_Left_RSC_HNT)
# Significant effects: HNT

# Left RSC RND
Geo_Left_RSC_RND <- polr(Geometric_Strategy_Four_Levels ~ Left_RSC_RND + Age_Months + Mean_FD +
                           Child_Gender + Parent_Ed_Cont,
                         data = Listwise_dat,
                         method = "probit",
                         Hess = TRUE)

summary(Geo_Left_RSC_RND)

Geo_Left_RSC_RND_table <- get_polr_table(Geo_Left_RSC_RND)
# Significant effects: None


# Left RSC RNI
Geo_Left_RSC_RNI <- polr(Geometric_Strategy_Four_Levels ~ Left_RSC_RNI + Age_Months + Mean_FD +
                           Child_Gender + Parent_Ed_Cont,
                         data = Listwise_dat,
                         method = "probit",
                         Hess = TRUE)

summary(Geo_Left_RSC_RNI)

Geo_Left_RSC_RNI_table <- get_polr_table(Geo_Left_RSC_RNI)
# Significant effects: None


# Left RSC RNT
Geo_Left_RSC_RNT <- polr(Geometric_Strategy_Four_Levels ~ Left_RSC_RNT + Age_Months + Mean_FD +
                           Child_Gender + Parent_Ed_Cont,
                         data = Listwise_dat,
                         method = "probit",
                         Hess = TRUE)

summary(Geo_Left_RSC_RNT)

Geo_Left_RSC_RNT_table <- get_polr_table(Geo_Left_RSC_RNT)
# Significant effects: None

# Running Right RSC Geometric Models ------------------------------------------------
# Right RSC FNT
Geo_Right_RSC_FNT <- polr(Geometric_Strategy_Four_Levels ~ Right_RSC_FNT + Age_Months + Mean_FD +
                            Child_Gender + Parent_Ed_Cont,
                          data = Listwise_dat,
                          method = "probit",
                          Hess = TRUE)

summary(Geo_Right_RSC_FNT)

Geo_Right_RSC_FNT_table <- get_polr_table(Geo_Right_RSC_FNT)
# Significant effects: None

# Right RSC HND
Geo_Right_RSC_HND <- polr(Geometric_Strategy_Four_Levels ~ Right_RSC_HND + Age_Months + Mean_FD +
                            Child_Gender + Parent_Ed_Cont,
                          data = Listwise_dat,
                          method = "probit",
                          Hess = TRUE)

summary(Geo_Right_RSC_HND)

Geo_Right_RSC_HND_table <- get_polr_table(Geo_Right_RSC_HND)
# Significant effects: None

# Right RSC HNI
Geo_Right_RSC_HNI <- polr(Geometric_Strategy_Four_Levels ~ Right_RSC_HNI + Age_Months + Mean_FD +
                            Child_Gender + Parent_Ed_Cont,
                          data = Listwise_dat,
                          method = "probit",
                          Hess = TRUE)

summary(Geo_Right_RSC_HNI)

Geo_Right_RSC_HNI_table <- get_polr_table(Geo_Right_RSC_HNI)
# Significant effects: HNI


# Right RSC HNT
Geo_Right_RSC_HNT <- polr(Geometric_Strategy_Four_Levels ~ Right_RSC_HNT + Age_Months + Mean_FD +
                            Child_Gender + Parent_Ed_Cont,
                          data = Listwise_dat,
                          method = "probit",
                          Hess = TRUE)

summary(Geo_Right_RSC_HNT)

Geo_Right_RSC_HNT_table <- get_polr_table(Geo_Right_RSC_HNT)
# Significant effects: HNT

# Right RSC RND
Geo_Right_RSC_RND <- polr(Geometric_Strategy_Four_Levels ~ Right_RSC_RND + Age_Months + Mean_FD +
                            Child_Gender + Parent_Ed_Cont,
                          data = Listwise_dat,
                          method = "probit",
                          Hess = TRUE)

summary(Geo_Right_RSC_RND)

Geo_Right_RSC_RND_table <- get_polr_table(Geo_Right_RSC_RND)
# Significant effects: None


# Right RSC RNI
Geo_Right_RSC_RNI <- polr(Geometric_Strategy_Four_Levels ~ Right_RSC_RNI + Age_Months + Mean_FD +
                            Child_Gender + Parent_Ed_Cont,
                          data = Listwise_dat,
                          method = "probit",
                          Hess = TRUE)

summary(Geo_Right_RSC_RNI)

Geo_Right_RSC_RNI_table <- get_polr_table(Geo_Right_RSC_RNI)
# Significant effects: None


# Right RSC RNT
Geo_Right_RSC_RNT <- polr(Geometric_Strategy_Four_Levels ~ Right_RSC_RNT + Age_Months + Mean_FD +
                            Child_Gender + Parent_Ed_Cont,
                          data = Listwise_dat,
                          method = "probit",
                          Hess = TRUE)

summary(Geo_Right_RSC_RNT)

Geo_Right_RSC_RNT_table <- get_polr_table(Geo_Right_RSC_RNT)
# Significant effects: None

# Running Left PHG Geometric Models ------------------------------------------------
# Left PHG FNT
Geo_Left_PHG_FNT <- polr(Geometric_Strategy_Four_Levels ~ Left_PHG_FNT + Age_Months + Mean_FD +
                           Child_Gender + Parent_Ed_Cont,
                         data = Listwise_dat,
                         method = "probit",
                         Hess = TRUE)

summary(Geo_Left_PHG_FNT)

Geo_Left_PHG_FNT_table <- get_polr_table(Geo_Left_PHG_FNT)
# Significant effects: None

# Left PHG HND
Geo_Left_PHG_HND <- polr(Geometric_Strategy_Four_Levels ~ Left_PHG_HND + Age_Months + Mean_FD +
                           Child_Gender + Parent_Ed_Cont,
                         data = Listwise_dat,
                         method = "probit",
                         Hess = TRUE)

summary(Geo_Left_PHG_HND)

Geo_Left_PHG_HND_table <- get_polr_table(Geo_Left_PHG_HND)
# Significant effects: None

# Left PHG HNI
Geo_Left_PHG_HNI <- polr(Geometric_Strategy_Four_Levels ~ Left_PHG_HNI + Age_Months + Mean_FD +
                           Child_Gender + Parent_Ed_Cont,
                         data = Listwise_dat,
                         method = "probit",
                         Hess = TRUE)

summary(Geo_Left_PHG_HNI)

Geo_Left_PHG_HNI_table <- get_polr_table(Geo_Left_PHG_HNI)
# Significant effects: HNI


# Left PHG HNT
Geo_Left_PHG_HNT <- polr(Geometric_Strategy_Four_Levels ~ Left_PHG_HNT + Age_Months + Mean_FD +
                           Child_Gender + Parent_Ed_Cont,
                         data = Listwise_dat,
                         method = "probit",
                         Hess = TRUE)

summary(Geo_Left_PHG_HNT)

Geo_Left_PHG_HNT_table <- get_polr_table(Geo_Left_PHG_HNT)
# Significant effects: HNT

# Left PHG RND
Geo_Left_PHG_RND <- polr(Geometric_Strategy_Four_Levels ~ Left_PHG_RND + Age_Months + Mean_FD +
                           Child_Gender + Parent_Ed_Cont,
                         data = Listwise_dat,
                         method = "probit",
                         Hess = TRUE)

summary(Geo_Left_PHG_RND)

Geo_Left_PHG_RND_table <- get_polr_table(Geo_Left_PHG_RND)
# Significant effects: RND


# Left PHG RNI
Geo_Left_PHG_RNI <- polr(Geometric_Strategy_Four_Levels ~ Left_PHG_RNI + Age_Months + Mean_FD +
                           Child_Gender + Parent_Ed_Cont,
                         data = Listwise_dat,
                         method = "probit",
                         Hess = TRUE)

summary(Geo_Left_PHG_RNI)

Geo_Left_PHG_RNI_table <- get_polr_table(Geo_Left_PHG_RNI)
# Significant effects: RNI


# Left PHG RNT
Geo_Left_PHG_RNT <- polr(Geometric_Strategy_Four_Levels ~ Left_PHG_RNT + Age_Months + Mean_FD +
                           Child_Gender + Parent_Ed_Cont,
                         data = Listwise_dat,
                         method = "probit",
                         Hess = TRUE)

summary(Geo_Left_PHG_RNT)

Geo_Left_PHG_RNT_table <- get_polr_table(Geo_Left_PHG_RNT)
# Significant effects: RNT

# Running Right PHG Geometric Models ------------------------------------------------
# Right PHG FNT
Geo_Right_PHG_FNT <- polr(Geometric_Strategy_Four_Levels ~ Right_PHG_FNT + Age_Months + Mean_FD +
                            Child_Gender + Parent_Ed_Cont,
                          data = Listwise_dat,
                          method = "probit",
                          Hess = TRUE)

summary(Geo_Right_PHG_FNT)

Geo_Right_PHG_FNT_table <- get_polr_table(Geo_Right_PHG_FNT)
# Significant effects: None

# Right PHG HND
Geo_Right_PHG_HND <- polr(Geometric_Strategy_Four_Levels ~ Right_PHG_HND + Age_Months + Mean_FD +
                            Child_Gender + Parent_Ed_Cont,
                          data = Listwise_dat,
                          method = "probit",
                          Hess = TRUE)

summary(Geo_Right_PHG_HND)

Geo_Right_PHG_HND_table <- get_polr_table(Geo_Right_PHG_HND)
# Significant effects: None

# Right PHG HNI
Geo_Right_PHG_HNI <- polr(Geometric_Strategy_Four_Levels ~ Right_PHG_HNI + Age_Months + Mean_FD +
                            Child_Gender + Parent_Ed_Cont,
                          data = Listwise_dat,
                          method = "probit",
                          Hess = TRUE)

summary(Geo_Right_PHG_HNI)

Geo_Right_PHG_HNI_table <- get_polr_table(Geo_Right_PHG_HNI)
# Significant effects: HNI


# Right PHG HNT
Geo_Right_PHG_HNT <- polr(Geometric_Strategy_Four_Levels ~ Right_PHG_HNT + Age_Months + Mean_FD +
                            Child_Gender + Parent_Ed_Cont,
                          data = Listwise_dat,
                          method = "probit",
                          Hess = TRUE)

summary(Geo_Right_PHG_HNT)

Geo_Right_PHG_HNT_table <- get_polr_table(Geo_Right_PHG_HNT)
# Significant effects: HNT

# Right PHG RND
Geo_Right_PHG_RND <- polr(Geometric_Strategy_Four_Levels ~ Right_PHG_RND + Age_Months + Mean_FD +
                            Child_Gender + Parent_Ed_Cont,
                          data = Listwise_dat,
                          method = "probit",
                          Hess = TRUE)

summary(Geo_Right_PHG_RND)

Geo_Right_PHG_RND_table <- get_polr_table(Geo_Right_PHG_RND)
# Significant effects: None


# Right PHG RNI
Geo_Right_PHG_RNI <- polr(Geometric_Strategy_Four_Levels ~ Right_PHG_RNI + Age_Months + Mean_FD +
                            Child_Gender + Parent_Ed_Cont,
                          data = Listwise_dat,
                          method = "probit",
                          Hess = TRUE)

summary(Geo_Right_PHG_RNI)

Geo_Right_PHG_RNI_table <- get_polr_table(Geo_Right_PHG_RNI)
# Significant effects: RNI


# Right PHG RNT
Geo_Right_PHG_RNT <- polr(Geometric_Strategy_Four_Levels ~ Right_PHG_RNT + Age_Months + Mean_FD +
                            Child_Gender + Parent_Ed_Cont,
                          data = Listwise_dat,
                          method = "probit",
                          Hess = TRUE)

summary(Geo_Right_PHG_RNT)

Geo_Right_PHG_RNT_table <- get_polr_table(Geo_Right_PHG_RNT)
# Significant effects: RNT

# Running LA Landmark Models ------------------------------------------------
# LA FNT
Landmark_LA_FNT <- polr(Featural_Strategy_5_Levels ~ LA_FNT + Age_Months + Mean_FD +
                          Child_Gender + Parent_Ed_Cont,
                        data = Listwise_dat,
                        method = "probit",
                        Hess = TRUE)

summary(Landmark_LA_FNT)

Landmark_LA_FNT_table <- get_polr_table(Landmark_LA_FNT)
# Significant effects: Age_Months

# LA HND
Landmark_LA_HND <- polr(Featural_Strategy_5_Levels ~ LA_HND + Age_Months + Mean_FD +
                          Child_Gender + Parent_Ed_Cont,
                        data = Listwise_dat,
                        method = "probit",
                        Hess = TRUE)

summary(Landmark_LA_HND)

Landmark_LA_HND_table <- get_polr_table(Landmark_LA_HND)
# Significant effects: Age_Months

# LA HNI
Landmark_LA_HNI <- polr(Featural_Strategy_5_Levels ~ LA_HNI + Age_Months + Mean_FD +
                          Child_Gender + Parent_Ed_Cont,
                        data = Listwise_dat,
                        method = "probit",
                        Hess = TRUE)

summary(Landmark_LA_HNI)

Landmark_LA_HNI_table <- get_polr_table(Landmark_LA_HNI)
# Significant effects: Age_Months


# LA HNT
Landmark_LA_HNT <- polr(Featural_Strategy_5_Levels ~ LA_HNT + Age_Months + Mean_FD +
                          Child_Gender + Parent_Ed_Cont,
                        data = Listwise_dat,
                        method = "probit",
                        Hess = TRUE)

summary(Landmark_LA_HNT)

Landmark_LA_HNT_table <- get_polr_table(Landmark_LA_HNT)
# Significant effects: Age_Months

# LA RND
Landmark_LA_RND <- polr(Featural_Strategy_5_Levels ~ LA_RND + Age_Months + Mean_FD +
                          Child_Gender + Parent_Ed_Cont,
                        data = Listwise_dat,
                        method = "probit",
                        Hess = TRUE)

summary(Landmark_LA_RND)

Landmark_LA_RND_table <- get_polr_table(Landmark_LA_RND)
# Significant effects: Age_Months


# LA RNI
Landmark_LA_RNI <- polr(Featural_Strategy_5_Levels ~ LA_RNI + Age_Months + Mean_FD +
                          Child_Gender + Parent_Ed_Cont,
                        data = Listwise_dat,
                        method = "probit",
                        Hess = TRUE)

summary(Landmark_LA_RNI)

Landmark_LA_RNI_table <- get_polr_table(Landmark_LA_RNI)
# Significant effects: Age_Months


# LA RNT
Landmark_LA_RNT <- polr(Featural_Strategy_5_Levels ~ LA_RNT + Age_Months + Mean_FD +
                          Child_Gender + Parent_Ed_Cont,
                        data = Listwise_dat,
                        method = "probit",
                        Hess = TRUE)

summary(Landmark_LA_RNT)

Landmark_LA_RNT_table <- get_polr_table(Landmark_LA_RNT)
# Significant effects: Age_Months

# Running RA Landmark Models ------------------------------------------------
# RA FNT
Landmark_RA_FNT <- polr(Featural_Strategy_5_Levels ~ RA_FNT + Age_Months + Mean_FD +
                          Child_Gender + Parent_Ed_Cont,
                        data = Listwise_dat,
                        method = "probit",
                        Hess = TRUE)

summary(Landmark_RA_FNT)

Landmark_RA_FNT_table <- get_polr_table(Landmark_RA_FNT)
# Significant effects: Age_Months

# RA HND
Landmark_RA_HND <- polr(Featural_Strategy_5_Levels ~ RA_HND + Age_Months + Mean_FD +
                          Child_Gender + Parent_Ed_Cont,
                        data = Listwise_dat,
                        method = "probit",
                        Hess = TRUE)

summary(Landmark_RA_HND)

Landmark_RA_HND_table <- get_polr_table(Landmark_RA_HND)
# Significant effects: Age_Months

# RA HNI
Landmark_RA_HNI <- polr(Featural_Strategy_5_Levels ~ RA_HNI + Age_Months + Mean_FD +
                          Child_Gender + Parent_Ed_Cont,
                        data = Listwise_dat,
                        method = "probit",
                        Hess = TRUE)

summary(Landmark_RA_HNI)

Landmark_RA_HNI_table <- get_polr_table(Landmark_RA_HNI)
# Significant effects: Age_Months


# RA HNT
Landmark_RA_HNT <- polr(Featural_Strategy_5_Levels ~ RA_HNT + Age_Months + Mean_FD +
                          Child_Gender + Parent_Ed_Cont,
                        data = Listwise_dat,
                        method = "probit",
                        Hess = TRUE)

summary(Landmark_RA_HNT)

Landmark_RA_HNT_table <- get_polr_table(Landmark_RA_HNT)
# Significant effects: Age_Months

# RA RND
Landmark_RA_RND <- polr(Featural_Strategy_5_Levels ~ RA_RND + Age_Months + Mean_FD +
                          Child_Gender + Parent_Ed_Cont,
                        data = Listwise_dat,
                        method = "probit",
                        Hess = TRUE)

summary(Landmark_RA_RND)

Landmark_RA_RND_table <- get_polr_table(Landmark_RA_RND)
# Significant effects: Age_Months

# RA RNI
Landmark_RA_RNI <- polr(Featural_Strategy_5_Levels ~ RA_RNI + Age_Months + Mean_FD +
                          Child_Gender + Parent_Ed_Cont,
                        data = Listwise_dat,
                        method = "probit",
                        Hess = TRUE)

summary(Landmark_RA_RNI)

Landmark_RA_RNI_table <- get_polr_table(Landmark_RA_RNI)
# Significant effects: Age_Months


# RA RNT
Landmark_RA_RNT <- polr(Featural_Strategy_5_Levels ~ RA_RNT + Age_Months + Mean_FD +
                          Child_Gender + Parent_Ed_Cont,
                        data = Listwise_dat,
                        method = "probit",
                        Hess = TRUE)

summary(Landmark_RA_RNT)

Landmark_RA_RNT_table <- get_polr_table(Landmark_RA_RNT)
# Significant effects: Age_Months 

# Running LP Landmark Models ------------------------------------------------
# LP FNT
Landmark_LP_FNT <- polr(Featural_Strategy_5_Levels ~ LP_FNT + Age_Months + Mean_FD +
                          Child_Gender + Parent_Ed_Cont,
                        data = Listwise_dat,
                        method = "probit",
                        Hess = TRUE)

summary(Landmark_LP_FNT)

Landmark_LP_FNT_table <- get_polr_table(Landmark_LP_FNT)
# Significant effects: Age_Months

# LP HND
Landmark_LP_HND <- polr(Featural_Strategy_5_Levels ~ LP_HND + Age_Months + Mean_FD +
                          Child_Gender + Parent_Ed_Cont,
                        data = Listwise_dat,
                        method = "probit",
                        Hess = TRUE)

summary(Landmark_LP_HND)

Landmark_LP_HND_table <- get_polr_table(Landmark_LP_HND)
# Significant effects: Age_Months

# LP HNI
Landmark_LP_HNI <- polr(Featural_Strategy_5_Levels ~ LP_HNI + Age_Months + Mean_FD +
                          Child_Gender + Parent_Ed_Cont,
                        data = Listwise_dat,
                        method = "probit",
                        Hess = TRUE)

summary(Landmark_LP_HNI)

Landmark_LP_HNI_table <- get_polr_table(Landmark_LP_HNI)
# Significant effects: Age_Months


# LP HNT
Landmark_LP_HNT <- polr(Featural_Strategy_5_Levels ~ LP_HNT + Age_Months + Mean_FD +
                          Child_Gender + Parent_Ed_Cont,
                        data = Listwise_dat,
                        method = "probit",
                        Hess = TRUE)

summary(Landmark_LP_HNT)

Landmark_LP_HNT_table <- get_polr_table(Landmark_LP_HNT)
# Significant effects: Age_Months

# LP RND
Landmark_LP_RND <- polr(Featural_Strategy_5_Levels ~ LP_RND + Age_Months + Mean_FD +
                          Child_Gender + Parent_Ed_Cont,
                        data = Listwise_dat,
                        method = "probit",
                        Hess = TRUE)

summary(Landmark_LP_RND)

Landmark_LP_RND_table <- get_polr_table(Landmark_LP_RND)
# Significant effects: Age_Months


# LP RNI
Landmark_LP_RNI <- polr(Featural_Strategy_5_Levels ~ LP_RNI + Age_Months + Mean_FD +
                          Child_Gender + Parent_Ed_Cont,
                        data = Listwise_dat,
                        method = "probit",
                        Hess = TRUE)

summary(Landmark_LP_RNI)

Landmark_LP_RNI_table <- get_polr_table(Landmark_LP_RNI)
# Significant effects: Age_Months


# LP RNT
Landmark_LP_RNT <- polr(Featural_Strategy_5_Levels ~ LP_RNT + Age_Months + Mean_FD +
                          Child_Gender + Parent_Ed_Cont,
                        data = Listwise_dat,
                        method = "probit",
                        Hess = TRUE)

summary(Landmark_LP_RNT)

Landmark_LP_RNT_table <- get_polr_table(Landmark_LP_RNT)
# Significant effects: Age_Months

# Running RP Landmark Models ------------------------------------------------
# RP FNT
Landmark_RP_FNT <- polr(Featural_Strategy_5_Levels ~ RP_FNT + Age_Months + Mean_FD +
                          Child_Gender + Parent_Ed_Cont,
                        data = Listwise_dat,
                        method = "probit",
                        Hess = TRUE)

summary(Landmark_RP_FNT)

Landmark_RP_FNT_table <- get_polr_table(Landmark_RP_FNT)
# Significant effects: Age_Months

# RP HND
Landmark_RP_HND <- polr(Featural_Strategy_5_Levels ~ RP_HND + Age_Months + Mean_FD +
                          Child_Gender + Parent_Ed_Cont,
                        data = Listwise_dat,
                        method = "probit",
                        Hess = TRUE)

summary(Landmark_RP_HND)

Landmark_RP_HND_table <- get_polr_table(Landmark_RP_HND)
# Significant effects: Age_Months

# RP HNI
Landmark_RP_HNI <- polr(Featural_Strategy_5_Levels ~ RP_HNI + Age_Months + Mean_FD +
                          Child_Gender + Parent_Ed_Cont,
                        data = Listwise_dat,
                        method = "probit",
                        Hess = TRUE)

summary(Landmark_RP_HNI)

Landmark_RP_HNI_table <- get_polr_table(Landmark_RP_HNI)
# Significant effects: Age_Months


# RP HNT
Landmark_RP_HNT <- polr(Featural_Strategy_5_Levels ~ RP_HNT + Age_Months + Mean_FD +
                          Child_Gender + Parent_Ed_Cont,
                        data = Listwise_dat,
                        method = "probit",
                        Hess = TRUE)

summary(Landmark_RP_HNT)

Landmark_RP_HNT_table <- get_polr_table(Landmark_RP_HNT)
# Significant effects: Age_Months

# RP RND
Landmark_RP_RND <- polr(Featural_Strategy_5_Levels ~ RP_RND + Age_Months + Mean_FD +
                          Child_Gender + Parent_Ed_Cont,
                        data = Listwise_dat,
                        method = "probit",
                        Hess = TRUE)

summary(Landmark_RP_RND)

Landmark_RP_RND_table <- get_polr_table(Landmark_RP_RND)
# Significant effects: Age_Months


# RP RNI
Landmark_RP_RNI <- polr(Featural_Strategy_5_Levels ~ RP_RNI + Age_Months + Mean_FD +
                          Child_Gender + Parent_Ed_Cont,
                        data = Listwise_dat,
                        method = "probit",
                        Hess = TRUE)

summary(Landmark_RP_RNI)

Landmark_RP_RNI_table <- get_polr_table(Landmark_RP_RNI)
# Significant effects: Age_Months


# RP RNT
Landmark_RP_RNT <- polr(Featural_Strategy_5_Levels ~ RP_RNT + Age_Months + Mean_FD +
                          Child_Gender + Parent_Ed_Cont,
                        data = Listwise_dat,
                        method = "probit",
                        Hess = TRUE)

summary(Landmark_RP_RNT)

Landmark_RP_RNT_table <- get_polr_table(Landmark_RP_RNT)
# Significant effects: Age_Months

# Running Left RSC Landmark Models ------------------------------------------------
# Left RSC FNT
Landmark_Left_RSC_FNT <- polr(Featural_Strategy_5_Levels ~ Left_RSC_FNT + Age_Months + Mean_FD +
                                Child_Gender + Parent_Ed_Cont,
                              data = Listwise_dat,
                              method = "probit",
                              Hess = TRUE)

summary(Landmark_Left_RSC_FNT)

Landmark_Left_RSC_FNT_table <- get_polr_table(Landmark_Left_RSC_FNT)
# Significant effects: Age_Months

# Left RSC HND
Landmark_Left_RSC_HND <- polr(Featural_Strategy_5_Levels ~ Left_RSC_HND + Age_Months + Mean_FD +
                                Child_Gender + Parent_Ed_Cont,
                              data = Listwise_dat,
                              method = "probit",
                              Hess = TRUE)

summary(Landmark_Left_RSC_HND)

Landmark_Left_RSC_HND_table <- get_polr_table(Landmark_Left_RSC_HND)
# Significant effects: Age_Months

# Left RSC HNI
Landmark_Left_RSC_HNI <- polr(Featural_Strategy_5_Levels ~ Left_RSC_HNI + Age_Months + Mean_FD +
                                Child_Gender + Parent_Ed_Cont,
                              data = Listwise_dat,
                              method = "probit",
                              Hess = TRUE)

summary(Landmark_Left_RSC_HNI)

Landmark_Left_RSC_HNI_table <- get_polr_table(Landmark_Left_RSC_HNI)
# Significant effects: Age_Months


# Left RSC HNT
Landmark_Left_RSC_HNT <- polr(Featural_Strategy_5_Levels ~ Left_RSC_HNT + Age_Months + Mean_FD +
                                Child_Gender + Parent_Ed_Cont,
                              data = Listwise_dat,
                              method = "probit",
                              Hess = TRUE)

summary(Landmark_Left_RSC_HNT)

Landmark_Left_RSC_HNT_table <- get_polr_table(Landmark_Left_RSC_HNT)
# Significant effects: Age_Months

# Left RSC RND
Landmark_Left_RSC_RND <- polr(Featural_Strategy_5_Levels ~ Left_RSC_RND + Age_Months + Mean_FD +
                                Child_Gender + Parent_Ed_Cont,
                              data = Listwise_dat,
                              method = "probit",
                              Hess = TRUE)

summary(Landmark_Left_RSC_RND)

Landmark_Left_RSC_RND_table <- get_polr_table(Landmark_Left_RSC_RND)
# Significant effects: Age_Months


# Left RSC RNI
Landmark_Left_RSC_RNI <- polr(Featural_Strategy_5_Levels ~ Left_RSC_RNI + Age_Months + Mean_FD +
                                Child_Gender + Parent_Ed_Cont,
                              data = Listwise_dat,
                              method = "probit",
                              Hess = TRUE)

summary(Landmark_Left_RSC_RNI)

Landmark_Left_RSC_RNI_table <- get_polr_table(Landmark_Left_RSC_RNI)
# Significant effects: Age_Months


# Left RSC RNT
Landmark_Left_RSC_RNT <- polr(Featural_Strategy_5_Levels ~ Left_RSC_RNT + Age_Months + Mean_FD +
                                Child_Gender + Parent_Ed_Cont,
                              data = Listwise_dat,
                              method = "probit",
                              Hess = TRUE)

summary(Landmark_Left_RSC_RNT)

Landmark_Left_RSC_RNT_table <- get_polr_table(Landmark_Left_RSC_RNT)
# Significant effects: Age_Months

# Running Right RSC Landmark Models ------------------------------------------------
# Right RSC FNT
Landmark_Right_RSC_FNT <- polr(Featural_Strategy_5_Levels ~ Right_RSC_FNT + Age_Months + Mean_FD +
                                 Child_Gender + Parent_Ed_Cont,
                               data = Listwise_dat,
                               method = "probit",
                               Hess = TRUE)

summary(Landmark_Right_RSC_FNT)

Landmark_Right_RSC_FNT_table <- get_polr_table(Landmark_Right_RSC_FNT)
# Significant effects: Age_Months

# Right RSC HND
Landmark_Right_RSC_HND <- polr(Featural_Strategy_5_Levels ~ Right_RSC_HND + Age_Months + Mean_FD +
                                 Child_Gender + Parent_Ed_Cont,
                               data = Listwise_dat,
                               method = "probit",
                               Hess = TRUE)

summary(Landmark_Right_RSC_HND)

Landmark_Right_RSC_HND_table <- get_polr_table(Landmark_Right_RSC_HND)
# Significant effects: Age_Months

# Right RSC HNI
Landmark_Right_RSC_HNI <- polr(Featural_Strategy_5_Levels ~ Right_RSC_HNI + Age_Months + Mean_FD +
                                 Child_Gender + Parent_Ed_Cont,
                               data = Listwise_dat,
                               method = "probit",
                               Hess = TRUE)

summary(Landmark_Right_RSC_HNI)

Landmark_Right_RSC_HNI_table <- get_polr_table(Landmark_Right_RSC_HNI)
# Significant effects: Age_Months


# Right RSC HNT
Landmark_Right_RSC_HNT <- polr(Featural_Strategy_5_Levels ~ Right_RSC_HNT + Age_Months + Mean_FD +
                                 Child_Gender + Parent_Ed_Cont,
                               data = Listwise_dat,
                               method = "probit",
                               Hess = TRUE)

summary(Landmark_Right_RSC_HNT)

Landmark_Right_RSC_HNT_table <- get_polr_table(Landmark_Right_RSC_HNT)
# Significant effects: Age_Months

# Right RSC RND
Landmark_Right_RSC_RND <- polr(Featural_Strategy_5_Levels ~ Right_RSC_RND + Age_Months + Mean_FD +
                                 Child_Gender + Parent_Ed_Cont,
                               data = Listwise_dat,
                               method = "probit",
                               Hess = TRUE)

summary(Landmark_Right_RSC_RND)

Landmark_Right_RSC_RND_table <- get_polr_table(Landmark_Right_RSC_RND)
# Significant effects: Age_Months


# Right RSC RNI
Landmark_Right_RSC_RNI <- polr(Featural_Strategy_5_Levels ~ Right_RSC_RNI + Age_Months + Mean_FD +
                                 Child_Gender + Parent_Ed_Cont,
                               data = Listwise_dat,
                               method = "probit",
                               Hess = TRUE)

summary(Landmark_Right_RSC_RNI)

Landmark_Right_RSC_RNI_table <- get_polr_table(Landmark_Right_RSC_RNI)
# Significant effects: Age_Months


# Right RSC RNT
Landmark_Right_RSC_RNT <- polr(Featural_Strategy_5_Levels ~ Right_RSC_RNT + Age_Months + Mean_FD +
                                 Child_Gender + Parent_Ed_Cont,
                               data = Listwise_dat,
                               method = "probit",
                               Hess = TRUE)

summary(Landmark_Right_RSC_RNT)

Landmark_Right_RSC_RNT_table <- get_polr_table(Landmark_Right_RSC_RNT)
# Significant effects: Age_Months

# Running Left PHG Landmark Models ------------------------------------------------
# Left PHG FNT
Landmark_Left_PHG_FNT <- polr(Featural_Strategy_5_Levels ~ Left_PHG_FNT + Age_Months + Mean_FD +
                                Child_Gender + Parent_Ed_Cont,
                              data = Listwise_dat,
                              method = "probit",
                              Hess = TRUE)

summary(Landmark_Left_PHG_FNT)

Landmark_Left_PHG_FNT_table <- get_polr_table(Landmark_Left_PHG_FNT)
# Significant effects: Age_Months

# Left PHG HND
Landmark_Left_PHG_HND <- polr(Featural_Strategy_5_Levels ~ Left_PHG_HND + Age_Months + Mean_FD +
                                Child_Gender + Parent_Ed_Cont,
                              data = Listwise_dat,
                              method = "probit",
                              Hess = TRUE)

summary(Landmark_Left_PHG_HND)

Landmark_Left_PHG_HND_table <- get_polr_table(Landmark_Left_PHG_HND)
# Significant effects: Age_Months

# Left PHG HNI
Landmark_Left_PHG_HNI <- polr(Featural_Strategy_5_Levels ~ Left_PHG_HNI + Age_Months + Mean_FD +
                                Child_Gender + Parent_Ed_Cont,
                              data = Listwise_dat,
                              method = "probit",
                              Hess = TRUE)

summary(Landmark_Left_PHG_HNI)

Landmark_Left_PHG_HNI_table <- get_polr_table(Landmark_Left_PHG_HNI)
# Significant effects: Age_Months


# Left PHG HNT
Landmark_Left_PHG_HNT <- polr(Featural_Strategy_5_Levels ~ Left_PHG_HNT + Age_Months + Mean_FD +
                                Child_Gender + Parent_Ed_Cont,
                              data = Listwise_dat,
                              method = "probit",
                              Hess = TRUE)

summary(Landmark_Left_PHG_HNT)

Landmark_Left_PHG_HNT_table <- get_polr_table(Landmark_Left_PHG_HNT)
# Significant effects: Age_Months

# Left PHG RND
Landmark_Left_PHG_RND <- polr(Featural_Strategy_5_Levels ~ Left_PHG_RND + Age_Months + Mean_FD +
                                Child_Gender + Parent_Ed_Cont,
                              data = Listwise_dat,
                              method = "probit",
                              Hess = TRUE)

summary(Landmark_Left_PHG_RND)

Landmark_Left_PHG_RND_table <- get_polr_table(Landmark_Left_PHG_RND)
# Significant effects: Age_Months


# Left PHG RNI
Landmark_Left_PHG_RNI <- polr(Featural_Strategy_5_Levels ~ Left_PHG_RNI + Age_Months + Mean_FD +
                                Child_Gender + Parent_Ed_Cont,
                              data = Listwise_dat,
                              method = "probit",
                              Hess = TRUE)

summary(Landmark_Left_PHG_RNI)

Landmark_Left_PHG_RNI_table <- get_polr_table(Landmark_Left_PHG_RNI)
# Significant effects: Age_Months


# Left PHG RNT
Landmark_Left_PHG_RNT <- polr(Featural_Strategy_5_Levels ~ Left_PHG_RNT + Age_Months + Mean_FD +
                                Child_Gender + Parent_Ed_Cont,
                              data = Listwise_dat,
                              method = "probit",
                              Hess = TRUE)

summary(Landmark_Left_PHG_RNT)

Landmark_Left_PHG_RNT_table <- get_polr_table(Landmark_Left_PHG_RNT)
# Significant effects: Age_Months

# Running Right PHG Landmark Models ------------------------------------------------
# Right PHG FNT
Landmark_Right_PHG_FNT <- polr(Featural_Strategy_5_Levels ~ Right_PHG_FNT + Age_Months + Mean_FD +
                                 Child_Gender + Parent_Ed_Cont,
                               data = Listwise_dat,
                               method = "probit",
                               Hess = TRUE)

summary(Landmark_Right_PHG_FNT)

Landmark_Right_PHG_FNT_table <- get_polr_table(Landmark_Right_PHG_FNT)
# Significant effects: Age_Months

# Right PHG HND
Landmark_Right_PHG_HND <- polr(Featural_Strategy_5_Levels ~ Right_PHG_HND + Age_Months + Mean_FD +
                                 Child_Gender + Parent_Ed_Cont,
                               data = Listwise_dat,
                               method = "probit",
                               Hess = TRUE)

summary(Landmark_Right_PHG_HND)

Landmark_Right_PHG_HND_table <- get_polr_table(Landmark_Right_PHG_HND)
# Significant effects: Age_Months

# Right PHG HNI
Landmark_Right_PHG_HNI <- polr(Featural_Strategy_5_Levels ~ Right_PHG_HNI + Age_Months + Mean_FD +
                                 Child_Gender + Parent_Ed_Cont,
                               data = Listwise_dat,
                               method = "probit",
                               Hess = TRUE)

summary(Landmark_Right_PHG_HNI)

Landmark_Right_PHG_HNI_table <- get_polr_table(Landmark_Right_PHG_HNI)
# Significant effects: Age_Months


# Right PHG HNT
Landmark_Right_PHG_HNT <- polr(Featural_Strategy_5_Levels ~ Right_PHG_HNT + Age_Months + Mean_FD +
                                 Child_Gender + Parent_Ed_Cont,
                               data = Listwise_dat,
                               method = "probit",
                               Hess = TRUE)

summary(Landmark_Right_PHG_HNT)

Landmark_Right_PHG_HNT_table <- get_polr_table(Landmark_Right_PHG_HNT)
# Significant effects: Age_Months

# Right PHG RND
Landmark_Right_PHG_RND <- polr(Featural_Strategy_5_Levels ~ Right_PHG_RND + Age_Months + Mean_FD +
                                 Child_Gender + Parent_Ed_Cont,
                               data = Listwise_dat,
                               method = "probit",
                               Hess = TRUE)

summary(Landmark_Right_PHG_RND)

Landmark_Right_PHG_RND_table <- get_polr_table(Landmark_Right_PHG_RND)
# Significant effects: Age_Months


# Right PHG RNI
Landmark_Right_PHG_RNI <- polr(Featural_Strategy_5_Levels ~ Right_PHG_RNI + Age_Months + Mean_FD +
                                 Child_Gender + Parent_Ed_Cont,
                               data = Listwise_dat,
                               method = "probit",
                               Hess = TRUE)

summary(Landmark_Right_PHG_RNI)

Landmark_Right_PHG_RNI_table <- get_polr_table(Landmark_Right_PHG_RNI)
# Significant effects: Age_Months


# Right PHG RNT
Landmark_Right_PHG_RNT <- polr(Featural_Strategy_5_Levels ~ Right_PHG_RNT + Age_Months + Mean_FD +
                                 Child_Gender + Parent_Ed_Cont,
                               data = Listwise_dat,
                               method = "probit",
                               Hess = TRUE)

summary(Landmark_Right_PHG_RNT)

Landmark_Right_PHG_RNT_table <- get_polr_table(Landmark_Right_PHG_RNT)
# Significant effects: Age_Months



# Making Combined Strategy and Error Variables -----------------------------------------------
Listwise_dat$Combined_Strategy_5_Levels <- factor(
  ifelse(Listwise_dat$Combined_Strategy %in% c(1, 2, 3), 3,
         ifelse(Listwise_dat$Combined_Strategy %in% c(7, 8), 8,
                Listwise_dat$Combined_Strategy)),
  ordered = TRUE
)

str(Listwise_dat$Combined_Strategy_5_Levels) # ordinal factor w/ 5 levels


Listwise_dat$Diagonal_Errors_Five_Levels <- factor(
  ifelse(Listwise_dat$Diagonal_Errors %in% c(4, 5, 6), 4, 
         Listwise_dat$Diagonal_Errors),
  ordered = TRUE
)

str(Listwise_dat$Diagonal_Errors_Five_Levels) # ordinal factor w/ 5 levels


Listwise_dat$Near_Errors_Three_Levels <- factor(
  ifelse(Listwise_dat$Near_Errors %in% c(2, 3, 4), 2, 
         Listwise_dat$Near_Errors),
  ordered = TRUE
)

str(Listwise_dat$Near_Errors_Three_Levels) # ordinal factor w/ 3 levels


Listwise_dat$Far_Errors_Three_Levels <- factor(
  ifelse(Listwise_dat$Far_Errors %in% c(2, 3, 4), 2, 
         Listwise_dat$Far_Errors),
  ordered = TRUE
)

str(Listwise_dat$Far_Errors_Three_Levels)


# Testing Combined Strategy -----------------------------------------------
# LA FNT
Combined_LA_FNT <- polr(Combined_Strategy_5_Levels ~ LA_FNT + Age_Months + Mean_FD +
                          Child_Gender + Parent_Ed_Cont,
                        data = Listwise_dat,
                        method = "probit",
                        Hess = TRUE)

summary(Combined_LA_FNT)

Combined_LA_FNT_table <- get_polr_table(Combined_LA_FNT)
# Significant effects: FNT and Age_Months

# LA HND
Combined_LA_HND <- polr(Combined_Strategy_5_Levels ~ LA_HND + Age_Months + Mean_FD +
                          Child_Gender + Parent_Ed_Cont,
                        data = Listwise_dat,
                        method = "probit",
                        Hess = TRUE)

summary(Combined_LA_HND)

Combined_LA_HND_table <- get_polr_table(Combined_LA_HND)
# Significant effects: Age_Months

# LA HNI
Combined_LA_HNI <- polr(Combined_Strategy_5_Levels ~ LA_HNI + Age_Months + Mean_FD +
                          Child_Gender + Parent_Ed_Cont,
                        data = Listwise_dat,
                        method = "probit",
                        Hess = TRUE)

summary(Combined_LA_HNI)

Combined_LA_HNI_table <- get_polr_table(Combined_LA_HNI)
# Significant effects: Age_Months


# LA HNT
Combined_LA_HNT <- polr(Combined_Strategy_5_Levels ~ LA_HNT + Age_Months + Mean_FD +
                          Child_Gender + Parent_Ed_Cont,
                        data = Listwise_dat,
                        method = "probit",
                        Hess = TRUE)

summary(Combined_LA_HNT)

Combined_LA_HNT_table <- get_polr_table(Combined_LA_HNT)
# Significant effects: HNT and Age_Months

# LA RND
Combined_LA_RND <- polr(Combined_Strategy_5_Levels ~ LA_RND + Age_Months + Mean_FD +
                          Child_Gender + Parent_Ed_Cont,
                        data = Listwise_dat,
                        method = "probit",
                        Hess = TRUE)

summary(Combined_LA_RND)

Combined_LA_RND_table <- get_polr_table(Combined_LA_RND)
# Significant effects: RND and Age_Months


# LA RNI
Combined_LA_RNI <- polr(Combined_Strategy_5_Levels ~ LA_RNI + Age_Months + Mean_FD +
                          Child_Gender + Parent_Ed_Cont,
                        data = Listwise_dat,
                        method = "probit",
                        Hess = TRUE)

summary(Combined_LA_RNI)

Combined_LA_RNI_table <- get_polr_table(Combined_LA_RNI)
# Significant effects: Age_Months


# LA RNT
Combined_LA_RNT <- polr(Combined_Strategy_5_Levels ~ LA_RNT + Age_Months + Mean_FD +
                          Child_Gender + Parent_Ed_Cont,
                        data = Listwise_dat,
                        method = "probit",
                        Hess = TRUE)

summary(Combined_LA_RNT)

Combined_LA_RNT_table <- get_polr_table(Combined_LA_RNT)
# Significant effects: Age_Months

# Running RA Geometric Models ------------------------------------------------
# RA FNT
Combined_RA_FNT <- polr(Combined_Strategy_5_Levels ~ RA_FNT + Age_Months + Mean_FD +
                          Child_Gender + Parent_Ed_Cont,
                        data = Listwise_dat,
                        method = "probit",
                        Hess = TRUE)

summary(Combined_RA_FNT)

Combined_RA_FNT_table <- get_polr_table(Combined_RA_FNT)
# Significant effects: Age_Months

# RA HND
Combined_RA_HND <- polr(Combined_Strategy_5_Levels ~ RA_HND + Age_Months + Mean_FD +
                          Child_Gender + Parent_Ed_Cont,
                        data = Listwise_dat,
                        method = "probit",
                        Hess = TRUE)

summary(Combined_RA_HND)

Combined_RA_HND_table <- get_polr_table(Combined_RA_HND)
# Significant effects: Age_Months

# RA HNI
Combined_RA_HNI <- polr(Combined_Strategy_5_Levels ~ RA_HNI + Age_Months + Mean_FD +
                          Child_Gender + Parent_Ed_Cont,
                        data = Listwise_dat,
                        method = "probit",
                        Hess = TRUE)

summary(Combined_RA_HNI)

Combined_RA_HNI_table <- get_polr_table(Combined_RA_HNI)
# Significant effects: Age_Months


# RA HNT
Combined_RA_HNT <- polr(Combined_Strategy_5_Levels ~ RA_HNT + Age_Months + Mean_FD +
                          Child_Gender + Parent_Ed_Cont,
                        data = Listwise_dat,
                        method = "probit",
                        Hess = TRUE)

summary(Combined_RA_HNT)

Combined_RA_HNT_table <- get_polr_table(Combined_RA_HNT)
# Significant effects: HNT and Age_Months

# RA RND
Combined_RA_RND <- polr(Combined_Strategy_5_Levels ~ RA_RND + Age_Months + Mean_FD +
                          Child_Gender + Parent_Ed_Cont,
                        data = Listwise_dat,
                        method = "probit",
                        Hess = TRUE)

summary(Combined_RA_RND)

Combined_RA_RND_table <- get_polr_table(Combined_RA_RND)
# Significant effects: Age_Months


# RA RNI
Combined_RA_RNI <- polr(Combined_Strategy_5_Levels ~ RA_RNI + Age_Months + Mean_FD +
                          Child_Gender + Parent_Ed_Cont,
                        data = Listwise_dat,
                        method = "probit",
                        Hess = TRUE)

summary(Combined_RA_RNI)

Combined_RA_RNI_table <- get_polr_table(Combined_RA_RNI)
# Significant effects: Age_Months


# RA RNT
Combined_RA_RNT <- polr(Combined_Strategy_5_Levels ~ RA_RNT + Age_Months + Mean_FD +
                          Child_Gender + Parent_Ed_Cont,
                        data = Listwise_dat,
                        method = "probit",
                        Hess = TRUE)

summary(Combined_RA_RNT)

Combined_RA_RNT_table <- get_polr_table(Combined_RA_RNT)
# Significant effects: Age_Months

# Running LP Geometric Models ------------------------------------------------
# LP FNT
Combined_LP_FNT <- polr(Combined_Strategy_5_Levels ~ LP_FNT + Age_Months + Mean_FD +
                          Child_Gender + Parent_Ed_Cont,
                        data = Listwise_dat,
                        method = "probit",
                        Hess = TRUE)

summary(Combined_LP_FNT)

Combined_LP_FNT_table <- get_polr_table(Combined_LP_FNT)
# Significant effects: Age_Months

# LP HND
Combined_LP_HND <- polr(Combined_Strategy_5_Levels ~ LP_HND + Age_Months + Mean_FD +
                          Child_Gender + Parent_Ed_Cont,
                        data = Listwise_dat,
                        method = "probit",
                        Hess = TRUE)

summary(Combined_LP_HND)

Combined_LP_HND_table <- get_polr_table(Combined_LP_HND)
# Significant effects: Age_Months

# LP HNI
Combined_LP_HNI <- polr(Combined_Strategy_5_Levels ~ LP_HNI + Age_Months + Mean_FD +
                          Child_Gender + Parent_Ed_Cont,
                        data = Listwise_dat,
                        method = "probit",
                        Hess = TRUE)

summary(Combined_LP_HNI)

Combined_LP_HNI_table <- get_polr_table(Combined_LP_HNI)
# Significant effects: Age_Months


# LP HNT
Combined_LP_HNT <- polr(Combined_Strategy_5_Levels ~ LP_HNT + Age_Months + Mean_FD +
                          Child_Gender + Parent_Ed_Cont,
                        data = Listwise_dat,
                        method = "probit",
                        Hess = TRUE)

summary(Combined_LP_HNT)

Combined_LP_HNT_table <- get_polr_table(Combined_LP_HNT)
# Significant effects: Age_Months

# LP RND
Combined_LP_RND <- polr(Combined_Strategy_5_Levels ~ LP_RND + Age_Months + Mean_FD +
                          Child_Gender + Parent_Ed_Cont,
                        data = Listwise_dat,
                        method = "probit",
                        Hess = TRUE)

summary(Combined_LP_RND)

Combined_LP_RND_table <- get_polr_table(Combined_LP_RND)
# Significant effects: Age_Months


# LP RNI
Combined_LP_RNI <- polr(Combined_Strategy_5_Levels ~ LP_RNI + Age_Months + Mean_FD +
                          Child_Gender + Parent_Ed_Cont,
                        data = Listwise_dat,
                        method = "probit",
                        Hess = TRUE)

summary(Combined_LP_RNI)

Combined_LP_RNI_table <- get_polr_table(Combined_LP_RNI)
# Significant effects: Age_Months


# LP RNT
Combined_LP_RNT <- polr(Combined_Strategy_5_Levels ~ LP_RNT + Age_Months + Mean_FD +
                          Child_Gender + Parent_Ed_Cont,
                        data = Listwise_dat,
                        method = "probit",
                        Hess = TRUE)

summary(Combined_LP_RNT)

Combined_LP_RNT_table <- get_polr_table(Combined_LP_RNT)
# Significant effects: Age_Months

# Running RP Geometric Models ------------------------------------------------
# RP FNT
Combined_RP_FNT <- polr(Combined_Strategy_5_Levels ~ RP_FNT + Age_Months + Mean_FD +
                          Child_Gender + Parent_Ed_Cont,
                        data = Listwise_dat,
                        method = "probit",
                        Hess = TRUE)

summary(Combined_RP_FNT)

Combined_RP_FNT_table <- get_polr_table(Combined_RP_FNT)
# Significant effects: Age_Months

# RP HND
Combined_RP_HND <- polr(Combined_Strategy_5_Levels ~ RP_HND + Age_Months + Mean_FD +
                          Child_Gender + Parent_Ed_Cont,
                        data = Listwise_dat,
                        method = "probit",
                        Hess = TRUE)

summary(Combined_RP_HND)

Combined_RP_HND_table <- get_polr_table(Combined_RP_HND)
# Significant effects: Age_Months

# RP HNI
Combined_RP_HNI <- polr(Combined_Strategy_5_Levels ~ RP_HNI + Age_Months + Mean_FD +
                          Child_Gender + Parent_Ed_Cont,
                        data = Listwise_dat,
                        method = "probit",
                        Hess = TRUE)

summary(Combined_RP_HNI)

Combined_RP_HNI_table <- get_polr_table(Combined_RP_HNI)
# Significant effects: Age_Months


# RP HNT
Combined_RP_HNT <- polr(Combined_Strategy_5_Levels ~ RP_HNT + Age_Months + Mean_FD +
                          Child_Gender + Parent_Ed_Cont,
                        data = Listwise_dat,
                        method = "probit",
                        Hess = TRUE)

summary(Combined_RP_HNT)

Combined_RP_HNT_table <- get_polr_table(Combined_RP_HNT)
# Significant effects: Age_Months

# RP RND
Combined_RP_RND <- polr(Combined_Strategy_5_Levels ~ RP_RND + Age_Months + Mean_FD +
                          Child_Gender + Parent_Ed_Cont,
                        data = Listwise_dat,
                        method = "probit",
                        Hess = TRUE)

summary(Combined_RP_RND)

Combined_RP_RND_table <- get_polr_table(Combined_RP_RND)
# Significant effects: Age_Months


# RP RNI
Combined_RP_RNI <- polr(Combined_Strategy_5_Levels ~ RP_RNI + Age_Months + Mean_FD +
                          Child_Gender + Parent_Ed_Cont,
                        data = Listwise_dat,
                        method = "probit",
                        Hess = TRUE)

summary(Combined_RP_RNI)

Combined_RP_RNI_table <- get_polr_table(Combined_RP_RNI)
# Significant effects: Age_Months


# RP RNT
Combined_RP_RNT <- polr(Combined_Strategy_5_Levels ~ RP_RNT + Age_Months + Mean_FD +
                          Child_Gender + Parent_Ed_Cont,
                        data = Listwise_dat,
                        method = "probit",
                        Hess = TRUE)

summary(Combined_RP_RNT)

Combined_RP_RNT_table <- get_polr_table(Combined_RP_RNT)
# Significant effects: Age_Months

# Running Left RSC Geometric Models ------------------------------------------------
# Left RSC FNT
Combined_Left_RSC_FNT <- polr(Combined_Strategy_5_Levels ~ Left_RSC_FNT + Age_Months + Mean_FD +
                                Child_Gender + Parent_Ed_Cont,
                              data = Listwise_dat,
                              method = "probit",
                              Hess = TRUE)

summary(Combined_Left_RSC_FNT)

Combined_Left_RSC_FNT_table <- get_polr_table(Combined_Left_RSC_FNT)
# Significant effects: Age_Months

# Left RSC HND
Combined_Left_RSC_HND <- polr(Combined_Strategy_5_Levels ~ Left_RSC_HND + Age_Months + Mean_FD +
                                Child_Gender + Parent_Ed_Cont,
                              data = Listwise_dat,
                              method = "probit",
                              Hess = TRUE)

summary(Combined_Left_RSC_HND)

Combined_Left_RSC_HND_table <- get_polr_table(Combined_Left_RSC_HND)
# Significant effects: Age_Months

# Left RSC HNI
Combined_Left_RSC_HNI <- polr(Combined_Strategy_5_Levels ~ Left_RSC_HNI + Age_Months + Mean_FD +
                                Child_Gender + Parent_Ed_Cont,
                              data = Listwise_dat,
                              method = "probit",
                              Hess = TRUE)

summary(Combined_Left_RSC_HNI)

Combined_Left_RSC_HNI_table <- get_polr_table(Combined_Left_RSC_HNI)
# Significant effects: Age_Months


# Left RSC HNT
Combined_Left_RSC_HNT <- polr(Combined_Strategy_5_Levels ~ Left_RSC_HNT + Age_Months + Mean_FD +
                                Child_Gender + Parent_Ed_Cont,
                              data = Listwise_dat,
                              method = "probit",
                              Hess = TRUE)

summary(Combined_Left_RSC_HNT)

Combined_Left_RSC_HNT_table <- get_polr_table(Combined_Left_RSC_HNT)
# Significant effects: Age_Months

# Left RSC RND
Combined_Left_RSC_RND <- polr(Combined_Strategy_5_Levels ~ Left_RSC_RND + Age_Months + Mean_FD +
                                Child_Gender + Parent_Ed_Cont,
                              data = Listwise_dat,
                              method = "probit",
                              Hess = TRUE)

summary(Combined_Left_RSC_RND)

Combined_Left_RSC_RND_table <- get_polr_table(Combined_Left_RSC_RND)
# Significant effects: Age_Months


# Left RSC RNI
Combined_Left_RSC_RNI <- polr(Combined_Strategy_5_Levels ~ Left_RSC_RNI + Age_Months + Mean_FD +
                                Child_Gender + Parent_Ed_Cont,
                              data = Listwise_dat,
                              method = "probit",
                              Hess = TRUE)

summary(Combined_Left_RSC_RNI)

Combined_Left_RSC_RNI_table <- get_polr_table(Combined_Left_RSC_RNI)
# Significant effects: Age_Months


# Left RSC RNT
Combined_Left_RSC_RNT <- polr(Combined_Strategy_5_Levels ~ Left_RSC_RNT + Age_Months + Mean_FD +
                                Child_Gender + Parent_Ed_Cont,
                              data = Listwise_dat,
                              method = "probit",
                              Hess = TRUE)

summary(Combined_Left_RSC_RNT)

Combined_Left_RSC_RNT_table <- get_polr_table(Combined_Left_RSC_RNT)
# Significant effects: Age_Months

# Running Right RSC Combined Models ------------------------------------------------
# Right RSC FNT
Combined_Right_RSC_FNT <- polr(Combined_Strategy_5_Levels ~ Right_RSC_FNT + Age_Months + Mean_FD +
                                 Child_Gender + Parent_Ed_Cont,
                               data = Listwise_dat,
                               method = "probit",
                               Hess = TRUE)

summary(Combined_Right_RSC_FNT)

Combined_Right_RSC_FNT_table <- get_polr_table(Combined_Right_RSC_FNT)
# Significant effects: Age_Months

# Right RSC HND
Combined_Right_RSC_HND <- polr(Combined_Strategy_5_Levels ~ Right_RSC_HND + Age_Months + Mean_FD +
                                 Child_Gender + Parent_Ed_Cont,
                               data = Listwise_dat,
                               method = "probit",
                               Hess = TRUE)

summary(Combined_Right_RSC_HND)

Combined_Right_RSC_HND_table <- get_polr_table(Combined_Right_RSC_HND)
# Significant effects: Age_Months

# Right RSC HNI
Combined_Right_RSC_HNI <- polr(Combined_Strategy_5_Levels ~ Right_RSC_HNI + Age_Months + Mean_FD +
                                 Child_Gender + Parent_Ed_Cont,
                               data = Listwise_dat,
                               method = "probit",
                               Hess = TRUE)

summary(Combined_Right_RSC_HNI)

Combined_Right_RSC_HNI_table <- get_polr_table(Combined_Right_RSC_HNI)
# Significant effects: Age_Months


# Right RSC HNT
Combined_Right_RSC_HNT <- polr(Combined_Strategy_5_Levels ~ Right_RSC_HNT + Age_Months + Mean_FD +
                                 Child_Gender + Parent_Ed_Cont,
                               data = Listwise_dat,
                               method = "probit",
                               Hess = TRUE)

summary(Combined_Right_RSC_HNT)

Combined_Right_RSC_HNT_table <- get_polr_table(Combined_Right_RSC_HNT)
# Significant effects: Age_Months

# Right RSC RND
Combined_Right_RSC_RND <- polr(Combined_Strategy_5_Levels ~ Right_RSC_RND + Age_Months + Mean_FD +
                                 Child_Gender + Parent_Ed_Cont,
                               data = Listwise_dat,
                               method = "probit",
                               Hess = TRUE)

summary(Combined_Right_RSC_RND)

Combined_Right_RSC_RND_table <- get_polr_table(Combined_Right_RSC_RND)
# Significant effects: Age_Months


# Right RSC RNI
Combined_Right_RSC_RNI <- polr(Combined_Strategy_5_Levels ~ Right_RSC_RNI + Age_Months + Mean_FD +
                                 Child_Gender + Parent_Ed_Cont,
                               data = Listwise_dat,
                               method = "probit",
                               Hess = TRUE)

summary(Combined_Right_RSC_RNI)

Combined_Right_RSC_RNI_table <- get_polr_table(Combined_Right_RSC_RNI)
# Significant effects: Age_Months


# Right RSC RNT
Combined_Right_RSC_RNT <- polr(Combined_Strategy_5_Levels ~ Right_RSC_RNT + Age_Months + Mean_FD +
                                 Child_Gender + Parent_Ed_Cont,
                               data = Listwise_dat,
                               method = "probit",
                               Hess = TRUE)

summary(Combined_Right_RSC_RNT)

Combined_Right_RSC_RNT_table <- get_polr_table(Combined_Right_RSC_RNT)
# Significant effects: Age_Months

# Running Left PHG Geometric Models ------------------------------------------------
# Left PHG FNT
Combined_Left_PHG_FNT <- polr(Combined_Strategy_5_Levels ~ Left_PHG_FNT + Age_Months + Mean_FD +
                                Child_Gender + Parent_Ed_Cont,
                              data = Listwise_dat,
                              method = "probit",
                              Hess = TRUE)

summary(Combined_Left_PHG_FNT)

Combined_Left_PHG_FNT_table <- get_polr_table(Combined_Left_PHG_FNT)
# Significant effects: Age_Months

# Left PHG HND
Combined_Left_PHG_HND <- polr(Combined_Strategy_5_Levels ~ Left_PHG_HND + Age_Months + Mean_FD +
                                Child_Gender + Parent_Ed_Cont,
                              data = Listwise_dat,
                              method = "probit",
                              Hess = TRUE)

summary(Combined_Left_PHG_HND)

Combined_Left_PHG_HND_table <- get_polr_table(Combined_Left_PHG_HND)
# Significant effects: Age_Months

# Left PHG HNI
Combined_Left_PHG_HNI <- polr(Combined_Strategy_5_Levels ~ Left_PHG_HNI + Age_Months + Mean_FD +
                                Child_Gender + Parent_Ed_Cont,
                              data = Listwise_dat,
                              method = "probit",
                              Hess = TRUE)

summary(Combined_Left_PHG_HNI)

Combined_Left_PHG_HNI_table <- get_polr_table(Combined_Left_PHG_HNI)
# Significant effects: Age_Months


# Left PHG HNT
Combined_Left_PHG_HNT <- polr(Combined_Strategy_5_Levels ~ Left_PHG_HNT + Age_Months + Mean_FD +
                                Child_Gender + Parent_Ed_Cont,
                              data = Listwise_dat,
                              method = "probit",
                              Hess = TRUE)

summary(Combined_Left_PHG_HNT)

Combined_Left_PHG_HNT_table <- get_polr_table(Combined_Left_PHG_HNT)
# Significant effects: Age_Months

# Left PHG RND
Combined_Left_PHG_RND <- polr(Combined_Strategy_5_Levels ~ Left_PHG_RND + Age_Months + Mean_FD +
                                Child_Gender + Parent_Ed_Cont,
                              data = Listwise_dat,
                              method = "probit",
                              Hess = TRUE)

summary(Combined_Left_PHG_RND)

Combined_Left_PHG_RND_table <- get_polr_table(Combined_Left_PHG_RND)
# Significant effects: Age_Months


# Left PHG RNI
Combined_Left_PHG_RNI <- polr(Combined_Strategy_5_Levels ~ Left_PHG_RNI + Age_Months + Mean_FD +
                                Child_Gender + Parent_Ed_Cont,
                              data = Listwise_dat,
                              method = "probit",
                              Hess = TRUE)

summary(Combined_Left_PHG_RNI)

Combined_Left_PHG_RNI_table <- get_polr_table(Combined_Left_PHG_RNI)
# Significant effects: Age_Months


# Left PHG RNT
Combined_Left_PHG_RNT <- polr(Combined_Strategy_5_Levels ~ Left_PHG_RNT + Age_Months + Mean_FD +
                                Child_Gender + Parent_Ed_Cont,
                              data = Listwise_dat,
                              method = "probit",
                              Hess = TRUE)

summary(Combined_Left_PHG_RNT)

Combined_Left_PHG_RNT_table <- get_polr_table(Combined_Left_PHG_RNT)
# Significant effects: Age_Months

# Running Right PHG Geometric Models ------------------------------------------------
# Right PHG FNT
Combined_Right_PHG_FNT <- polr(Combined_Strategy_5_Levels ~ Right_PHG_FNT + Age_Months + Mean_FD +
                                 Child_Gender + Parent_Ed_Cont,
                               data = Listwise_dat,
                               method = "probit",
                               Hess = TRUE)

summary(Combined_Right_PHG_FNT)

Combined_Right_PHG_FNT_table <- get_polr_table(Combined_Right_PHG_FNT)
# Significant effects: Age_Months

# Right PHG HND
Combined_Right_PHG_HND <- polr(Combined_Strategy_5_Levels ~ Right_PHG_HND + Age_Months + Mean_FD +
                                 Child_Gender + Parent_Ed_Cont,
                               data = Listwise_dat,
                               method = "probit",
                               Hess = TRUE)

summary(Combined_Right_PHG_HND)

Combined_Right_PHG_HND_table <- get_polr_table(Combined_Right_PHG_HND)
# Significant effects: Age_Months

# Right PHG HNI
Combined_Right_PHG_HNI <- polr(Combined_Strategy_5_Levels ~ Right_PHG_HNI + Age_Months + Mean_FD +
                                 Child_Gender + Parent_Ed_Cont,
                               data = Listwise_dat,
                               method = "probit",
                               Hess = TRUE)

summary(Combined_Right_PHG_HNI)

Combined_Right_PHG_HNI_table <- get_polr_table(Combined_Right_PHG_HNI)
# Significant effects: Age_Months


# Right PHG HNT
Combined_Right_PHG_HNT <- polr(Combined_Strategy_5_Levels ~ Right_PHG_HNT + Age_Months + Mean_FD +
                                 Child_Gender + Parent_Ed_Cont,
                               data = Listwise_dat,
                               method = "probit",
                               Hess = TRUE)

summary(Combined_Right_PHG_HNT)

Combined_Right_PHG_HNT_table <- get_polr_table(Combined_Right_PHG_HNT)
# Significant effects: Age_Months

# Right PHG RND
Combined_Right_PHG_RND <- polr(Combined_Strategy_5_Levels ~ Right_PHG_RND + Age_Months + Mean_FD +
                                 Child_Gender + Parent_Ed_Cont,
                               data = Listwise_dat,
                               method = "probit",
                               Hess = TRUE)

summary(Combined_Right_PHG_RND)

Combined_Right_PHG_RND_table <- get_polr_table(Combined_Right_PHG_RND)
# Significant effects: Age_Months


# Right PHG RNI
Combined_Right_PHG_RNI <- polr(Combined_Strategy_5_Levels ~ Right_PHG_RNI + Age_Months + Mean_FD +
                                 Child_Gender + Parent_Ed_Cont,
                               data = Listwise_dat,
                               method = "probit",
                               Hess = TRUE)

summary(Combined_Right_PHG_RNI)

Combined_Right_PHG_RNI_table <- get_polr_table(Combined_Right_PHG_RNI)
# Significant effects: Age_Months


# Right PHG RNT
Combined_Right_PHG_RNT <- polr(Combined_Strategy_5_Levels ~ Right_PHG_RNT + Age_Months + Mean_FD +
                                 Child_Gender + Parent_Ed_Cont,
                               data = Listwise_dat,
                               method = "probit",
                               Hess = TRUE)

summary(Combined_Right_PHG_RNT)

Combined_Right_PHG_RNT_table <- get_polr_table(Combined_Right_PHG_RNT)
# Significant effects: Age_Months

# Testing Diagonal Errors -----------------------------------------------
# LA FNT
DI_Errors_LA_FNT <- polr(Diagonal_Errors_Five_Levels ~ LA_FNT + Age_Months + Mean_FD +
                           Child_Gender + Parent_Ed_Cont,
                         data = Listwise_dat,
                         method = "probit",
                         Hess = TRUE)

summary(DI_Errors_LA_FNT)

DI_Errors_LA_FNT_table <- get_polr_table(DI_Errors_LA_FNT)
# Significant effects: Age_Months

# LA HND
DI_Errors_LA_HND <- polr(Diagonal_Errors_Five_Levels ~ LA_HND + Age_Months + Mean_FD +
                           Child_Gender + Parent_Ed_Cont,
                         data = Listwise_dat,
                         method = "probit",
                         Hess = TRUE)

summary(DI_Errors_LA_HND)

DI_Errors_LA_HND_table <- get_polr_table(DI_Errors_LA_HND)
# Significant effects: Age_Months

# LA HNI
DI_Errors_LA_HNI <- polr(Diagonal_Errors_Five_Levels ~ LA_HNI + Age_Months + Mean_FD +
                           Child_Gender + Parent_Ed_Cont,
                         data = Listwise_dat,
                         method = "probit",
                         Hess = TRUE)

summary(DI_Errors_LA_HNI)

DI_Errors_LA_HNI_table <- get_polr_table(DI_Errors_LA_HNI)
# Significant effects: Age_Months


# LA HNT
DI_Errors_LA_HNT <- polr(Diagonal_Errors_Five_Levels ~ LA_HNT + Age_Months + Mean_FD +
                           Child_Gender + Parent_Ed_Cont,
                         data = Listwise_dat,
                         method = "probit",
                         Hess = TRUE)

summary(DI_Errors_LA_HNT)

DI_Errors_LA_HNT_table <- get_polr_table(DI_Errors_LA_HNT)
# Significant effects: Age_Months

# LA RND
DI_Errors_LA_RND <- polr(Diagonal_Errors_Five_Levels ~ LA_RND + Age_Months + Mean_FD +
                           Child_Gender + Parent_Ed_Cont,
                         data = Listwise_dat,
                         method = "probit",
                         Hess = TRUE)

summary(DI_Errors_LA_RND)

DI_Errors_LA_RND_table <- get_polr_table(DI_Errors_LA_RND)
# Significant effects: Age_Months


# LA RNI
DI_Errors_LA_RNI <- polr(Diagonal_Errors_Five_Levels ~ LA_RNI + Age_Months + Mean_FD +
                           Child_Gender + Parent_Ed_Cont,
                         data = Listwise_dat,
                         method = "probit",
                         Hess = TRUE)

summary(DI_Errors_LA_RNI)

DI_Errors_LA_RNI_table <- get_polr_table(DI_Errors_LA_RNI)
# Significant effects: Age_Months


# LA RNT
DI_Errors_LA_RNT <- polr(Diagonal_Errors_Five_Levels ~ LA_RNT + Age_Months + Mean_FD +
                           Child_Gender + Parent_Ed_Cont,
                         data = Listwise_dat,
                         method = "probit",
                         Hess = TRUE)

summary(DI_Errors_LA_RNT)

DI_Errors_LA_RNT_table <- get_polr_table(DI_Errors_LA_RNT)
# Significant effects: Age_Months

# Running RA Geometric Models ------------------------------------------------
# RA FNT
DI_Errors_RA_FNT <- polr(Diagonal_Errors_Five_Levels ~ RA_FNT + Age_Months + Mean_FD +
                           Child_Gender + Parent_Ed_Cont,
                         data = Listwise_dat,
                         method = "probit",
                         Hess = TRUE)

summary(DI_Errors_RA_FNT)

DI_Errors_RA_FNT_table <- get_polr_table(DI_Errors_RA_FNT)
# Significant effects: Age_Months

# RA HND
DI_Errors_RA_HND <- polr(Diagonal_Errors_Five_Levels ~ RA_HND + Age_Months + Mean_FD +
                           Child_Gender + Parent_Ed_Cont,
                         data = Listwise_dat,
                         method = "probit",
                         Hess = TRUE)

summary(DI_Errors_RA_HND)

DI_Errors_RA_HND_table <- get_polr_table(DI_Errors_RA_HND)
# Significant effects: HND and Age_Months

# RA HNI
DI_Errors_RA_HNI <- polr(Diagonal_Errors_Five_Levels ~ RA_HNI + Age_Months + Mean_FD +
                           Child_Gender + Parent_Ed_Cont,
                         data = Listwise_dat,
                         method = "probit",
                         Hess = TRUE)

summary(DI_Errors_RA_HNI)

DI_Errors_RA_HNI_table <- get_polr_table(DI_Errors_RA_HNI)
# Significant effects: Age_Months


# RA HNT
DI_Errors_RA_HNT <- polr(Diagonal_Errors_Five_Levels ~ RA_HNT + Age_Months + Mean_FD +
                           Child_Gender + Parent_Ed_Cont,
                         data = Listwise_dat,
                         method = "probit",
                         Hess = TRUE)

summary(DI_Errors_RA_HNT)

DI_Errors_RA_HNT_table <- get_polr_table(DI_Errors_RA_HNT)
# Significant effects: Age_Months

# RA RND
DI_Errors_RA_RND <- polr(Diagonal_Errors_Five_Levels ~ RA_RND + Age_Months + Mean_FD +
                           Child_Gender + Parent_Ed_Cont,
                         data = Listwise_dat,
                         method = "probit",
                         Hess = TRUE)

summary(DI_Errors_RA_RND)

DI_Errors_RA_RND_table <- get_polr_table(DI_Errors_RA_RND)
# Significant effects: RND and Age_Months


# RA RNI
DI_Errors_RA_RNI <- polr(Diagonal_Errors_Five_Levels ~ RA_RNI + Age_Months + Mean_FD +
                           Child_Gender + Parent_Ed_Cont,
                         data = Listwise_dat,
                         method = "probit",
                         Hess = TRUE)

summary(DI_Errors_RA_RNI)

DI_Errors_RA_RNI_table <- get_polr_table(DI_Errors_RA_RNI)
# Significant effects: Age_Months


# RA RNT
DI_Errors_RA_RNT <- polr(Diagonal_Errors_Five_Levels ~ RA_RNT + Age_Months + Mean_FD +
                           Child_Gender + Parent_Ed_Cont,
                         data = Listwise_dat,
                         method = "probit",
                         Hess = TRUE)

summary(DI_Errors_RA_RNT)

DI_Errors_RA_RNT_table <- get_polr_table(DI_Errors_RA_RNT)
# Significant effects: RNT and Age_Months

# Running LP Geometric Models ------------------------------------------------
# LP FNT
DI_Errors_LP_FNT <- polr(Diagonal_Errors_Five_Levels ~ LP_FNT + Age_Months + Mean_FD +
                           Child_Gender + Parent_Ed_Cont,
                         data = Listwise_dat,
                         method = "probit",
                         Hess = TRUE)

summary(DI_Errors_LP_FNT)

DI_Errors_LP_FNT_table <- get_polr_table(DI_Errors_LP_FNT)
# Significant effects: None

# LP HND
DI_Errors_LP_HND <- polr(Diagonal_Errors_Five_Levels ~ LP_HND + Age_Months + Mean_FD +
                           Child_Gender + Parent_Ed_Cont,
                         data = Listwise_dat,
                         method = "probit",
                         Hess = TRUE)

summary(DI_Errors_LP_HND)

DI_Errors_LP_HND_table <- get_polr_table(DI_Errors_LP_HND)
# Significant effects: Age_Months

# LP HNI
DI_Errors_LP_HNI <- polr(Diagonal_Errors_Five_Levels ~ LP_HNI + Age_Months + Mean_FD +
                           Child_Gender + Parent_Ed_Cont,
                         data = Listwise_dat,
                         method = "probit",
                         Hess = TRUE)

summary(DI_Errors_LP_HNI)

DI_Errors_LP_HNI_table <- get_polr_table(DI_Errors_LP_HNI)
# Significant effects: Age_Months


# LP HNT
DI_Errors_LP_HNT <- polr(Diagonal_Errors_Five_Levels ~ LP_HNT + Age_Months + Mean_FD +
                           Child_Gender + Parent_Ed_Cont,
                         data = Listwise_dat,
                         method = "probit",
                         Hess = TRUE)

summary(DI_Errors_LP_HNT)

DI_Errors_LP_HNT_table <- get_polr_table(DI_Errors_LP_HNT)
# Significant effects: None

# LP RND
DI_Errors_LP_RND <- polr(Diagonal_Errors_Five_Levels ~ LP_RND + Age_Months + Mean_FD +
                           Child_Gender + Parent_Ed_Cont,
                         data = Listwise_dat,
                         method = "probit",
                         Hess = TRUE)

summary(DI_Errors_LP_RND)

DI_Errors_LP_RND_table <- get_polr_table(DI_Errors_LP_RND)
# Significant effects: None


# LP RNI
DI_Errors_LP_RNI <- polr(Diagonal_Errors_Five_Levels ~ LP_RNI + Age_Months + Mean_FD +
                           Child_Gender + Parent_Ed_Cont,
                         data = Listwise_dat,
                         method = "probit",
                         Hess = TRUE)

summary(DI_Errors_LP_RNI)

DI_Errors_LP_RNI_table <- get_polr_table(DI_Errors_LP_RNI)
# Significant effects: Age_Months


# LP RNT
DI_Errors_LP_RNT <- polr(Diagonal_Errors_Five_Levels ~ LP_RNT + Age_Months + Mean_FD +
                           Child_Gender + Parent_Ed_Cont,
                         data = Listwise_dat,
                         method = "probit",
                         Hess = TRUE)

summary(DI_Errors_LP_RNT)

DI_Errors_LP_RNT_table <- get_polr_table(DI_Errors_LP_RNT)
# Significant effects: Age_Months

# Running RP Geometric Models ------------------------------------------------
# RP FNT
DI_Errors_RP_FNT <- polr(Diagonal_Errors_Five_Levels ~ RP_FNT + Age_Months + Mean_FD +
                           Child_Gender + Parent_Ed_Cont,
                         data = Listwise_dat,
                         method = "probit",
                         Hess = TRUE)

summary(DI_Errors_RP_FNT)

DI_Errors_RP_FNT_table <- get_polr_table(DI_Errors_RP_FNT)
# Significant effects: Age_Months

# RP HND
DI_Errors_RP_HND <- polr(Diagonal_Errors_Five_Levels ~ RP_HND + Age_Months + Mean_FD +
                           Child_Gender + Parent_Ed_Cont,
                         data = Listwise_dat,
                         method = "probit",
                         Hess = TRUE)

summary(DI_Errors_RP_HND)

DI_Errors_RP_HND_table <- get_polr_table(DI_Errors_RP_HND)
# Significant effects: Age_Months

# RP HNI
DI_Errors_RP_HNI <- polr(Diagonal_Errors_Five_Levels ~ RP_HNI + Age_Months + Mean_FD +
                           Child_Gender + Parent_Ed_Cont,
                         data = Listwise_dat,
                         method = "probit",
                         Hess = TRUE)

summary(DI_Errors_RP_HNI)

DI_Errors_RP_HNI_table <- get_polr_table(DI_Errors_RP_HNI)
# Significant effects: Age_Months


# RP HNT
DI_Errors_RP_HNT <- polr(Diagonal_Errors_Five_Levels ~ RP_HNT + Age_Months + Mean_FD +
                           Child_Gender + Parent_Ed_Cont,
                         data = Listwise_dat,
                         method = "probit",
                         Hess = TRUE)

summary(DI_Errors_RP_HNT)

DI_Errors_RP_HNT_table <- get_polr_table(DI_Errors_RP_HNT)
# Significant effects: Age_Months

# RP RND
DI_Errors_RP_RND <- polr(Diagonal_Errors_Five_Levels ~ RP_RND + Age_Months + Mean_FD +
                           Child_Gender + Parent_Ed_Cont,
                         data = Listwise_dat,
                         method = "probit",
                         Hess = TRUE)

summary(DI_Errors_RP_RND)

DI_Errors_RP_RND_table <- get_polr_table(DI_Errors_RP_RND)
# Significant effects: Age_Months


# RP RNI
DI_Errors_RP_RNI <- polr(Diagonal_Errors_Five_Levels ~ RP_RNI + Age_Months + Mean_FD +
                           Child_Gender + Parent_Ed_Cont,
                         data = Listwise_dat,
                         method = "probit",
                         Hess = TRUE)

summary(DI_Errors_RP_RNI)

DI_Errors_RP_RNI_table <- get_polr_table(DI_Errors_RP_RNI)
# Significant effects: Age_Months


# RP RNT
DI_Errors_RP_RNT <- polr(Diagonal_Errors_Five_Levels ~ RP_RNT + Age_Months + Mean_FD +
                           Child_Gender + Parent_Ed_Cont,
                         data = Listwise_dat,
                         method = "probit",
                         Hess = TRUE)

summary(DI_Errors_RP_RNT)

DI_Errors_RP_RNT_table <- get_polr_table(DI_Errors_RP_RNT)
# Significant effects: Age_Months

# Running Left RSC Geometric Models ------------------------------------------------
# Left RSC FNT
DI_Errors_Left_RSC_FNT <- polr(Diagonal_Errors_Five_Levels ~ Left_RSC_FNT + Age_Months + Mean_FD +
                                 Child_Gender + Parent_Ed_Cont,
                               data = Listwise_dat,
                               method = "probit",
                               Hess = TRUE)

summary(DI_Errors_Left_RSC_FNT)

DI_Errors_Left_RSC_FNT_table <- get_polr_table(DI_Errors_Left_RSC_FNT)
# Significant effects: Age_Months

# Left RSC HND
DI_Errors_Left_RSC_HND <- polr(Diagonal_Errors_Five_Levels ~ Left_RSC_HND + Age_Months + Mean_FD +
                                 Child_Gender + Parent_Ed_Cont,
                               data = Listwise_dat,
                               method = "probit",
                               Hess = TRUE)

summary(DI_Errors_Left_RSC_HND)

DI_Errors_Left_RSC_HND_table <- get_polr_table(DI_Errors_Left_RSC_HND)
# Significant effects: Age_Months

# Left RSC HNI
DI_Errors_Left_RSC_HNI <- polr(Diagonal_Errors_Five_Levels ~ Left_RSC_HNI + Age_Months + Mean_FD +
                                 Child_Gender + Parent_Ed_Cont,
                               data = Listwise_dat,
                               method = "probit",
                               Hess = TRUE)

summary(DI_Errors_Left_RSC_HNI)

DI_Errors_Left_RSC_HNI_table <- get_polr_table(DI_Errors_Left_RSC_HNI)
# Significant effects: Age_Months


# Left RSC HNT
DI_Errors_Left_RSC_HNT <- polr(Diagonal_Errors_Five_Levels ~ Left_RSC_HNT + Age_Months + Mean_FD +
                                 Child_Gender + Parent_Ed_Cont,
                               data = Listwise_dat,
                               method = "probit",
                               Hess = TRUE)

summary(DI_Errors_Left_RSC_HNT)

DI_Errors_Left_RSC_HNT_table <- get_polr_table(DI_Errors_Left_RSC_HNT)
# Significant effects: Age_Months

# Left RSC RND
DI_Errors_Left_RSC_RND <- polr(Diagonal_Errors_Five_Levels ~ Left_RSC_RND + Age_Months + Mean_FD +
                                 Child_Gender + Parent_Ed_Cont,
                               data = Listwise_dat,
                               method = "probit",
                               Hess = TRUE)

summary(DI_Errors_Left_RSC_RND)

DI_Errors_Left_RSC_RND_table <- get_polr_table(DI_Errors_Left_RSC_RND)
# Significant effects: Age_Months


# Left RSC RNI
DI_Errors_Left_RSC_RNI <- polr(Diagonal_Errors_Five_Levels ~ Left_RSC_RNI + Age_Months + Mean_FD +
                                 Child_Gender + Parent_Ed_Cont,
                               data = Listwise_dat,
                               method = "probit",
                               Hess = TRUE)

summary(DI_Errors_Left_RSC_RNI)

DI_Errors_Left_RSC_RNI_table <- get_polr_table(DI_Errors_Left_RSC_RNI)
# Significant effects: Age_Months


# Left RSC RNT
DI_Errors_Left_RSC_RNT <- polr(Diagonal_Errors_Five_Levels ~ Left_RSC_RNT + Age_Months + Mean_FD +
                                 Child_Gender + Parent_Ed_Cont,
                               data = Listwise_dat,
                               method = "probit",
                               Hess = TRUE)

summary(DI_Errors_Left_RSC_RNT)

DI_Errors_Left_RSC_RNT_table <- get_polr_table(DI_Errors_Left_RSC_RNT)
# Significant effects: Age_Months

# Running Right RSC Geometric Models ------------------------------------------------
# Right RSC FNT
DI_Errors_Right_RSC_FNT <- polr(Diagonal_Errors_Five_Levels ~ Right_RSC_FNT + Age_Months + Mean_FD +
                                  Child_Gender + Parent_Ed_Cont,
                                data = Listwise_dat,
                                method = "probit",
                                Hess = TRUE)

summary(DI_Errors_Right_RSC_FNT)

DI_Errors_Right_RSC_FNT_table <- get_polr_table(DI_Errors_Right_RSC_FNT)
# Significant effects: Age_Months

# Right RSC HND
DI_Errors_Right_RSC_HND <- polr(Diagonal_Errors_Five_Levels ~ Right_RSC_HND + Age_Months + Mean_FD +
                                  Child_Gender + Parent_Ed_Cont,
                                data = Listwise_dat,
                                method = "probit",
                                Hess = TRUE)

summary(DI_Errors_Right_RSC_HND)

DI_Errors_Right_RSC_HND_table <- get_polr_table(DI_Errors_Right_RSC_HND)
# Significant effects: Age_Months

# Right RSC HNI
DI_Errors_Right_RSC_HNI <- polr(Diagonal_Errors_Five_Levels ~ Right_RSC_HNI + Age_Months + Mean_FD +
                                  Child_Gender + Parent_Ed_Cont,
                                data = Listwise_dat,
                                method = "probit",
                                Hess = TRUE)

summary(DI_Errors_Right_RSC_HNI)

DI_Errors_Right_RSC_HNI_table <- get_polr_table(DI_Errors_Right_RSC_HNI)
# Significant effects: None


# Right RSC HNT
DI_Errors_Right_RSC_HNT <- polr(Diagonal_Errors_Five_Levels ~ Right_RSC_HNT + Age_Months + Mean_FD +
                                  Child_Gender + Parent_Ed_Cont,
                                data = Listwise_dat,
                                method = "probit",
                                Hess = TRUE)

summary(DI_Errors_Right_RSC_HNT)

DI_Errors_Right_RSC_HNT_table <- get_polr_table(DI_Errors_Right_RSC_HNT)
# Significant effects: None

# Right RSC RND
DI_Errors_Right_RSC_RND <- polr(Diagonal_Errors_Five_Levels ~ Right_RSC_RND + Age_Months + Mean_FD +
                                  Child_Gender + Parent_Ed_Cont,
                                data = Listwise_dat,
                                method = "probit",
                                Hess = TRUE)

summary(DI_Errors_Right_RSC_RND)

DI_Errors_Right_RSC_RND_table <- get_polr_table(DI_Errors_Right_RSC_RND)
# Significant effects: Age_Months


# Right RSC RNI
DI_Errors_Right_RSC_RNI <- polr(Diagonal_Errors_Five_Levels ~ Right_RSC_RNI + Age_Months + Mean_FD +
                                  Child_Gender + Parent_Ed_Cont,
                                data = Listwise_dat,
                                method = "probit",
                                Hess = TRUE)

summary(DI_Errors_Right_RSC_RNI)

DI_Errors_Right_RSC_RNI_table <- get_polr_table(DI_Errors_Right_RSC_RNI)
# Significant effects: Age_Months


# Right RSC RNT
DI_Errors_Right_RSC_RNT <- polr(Diagonal_Errors_Five_Levels ~ Right_RSC_RNT + Age_Months + Mean_FD +
                                  Child_Gender + Parent_Ed_Cont,
                                data = Listwise_dat,
                                method = "probit",
                                Hess = TRUE)

summary(DI_Errors_Right_RSC_RNT)

DI_Errors_Right_RSC_RNT_table <- get_polr_table(DI_Errors_Right_RSC_RNT)
# Significant effects: Age_Months

# Running Left PHG Geometric Models ------------------------------------------------
# Left PHG FNT
DI_Errors_Left_PHG_FNT <- polr(Diagonal_Errors_Five_Levels ~ Left_PHG_FNT + Age_Months + Mean_FD +
                                 Child_Gender + Parent_Ed_Cont,
                               data = Listwise_dat,
                               method = "probit",
                               Hess = TRUE)

summary(DI_Errors_Left_PHG_FNT)

DI_Errors_Left_PHG_FNT_table <- get_polr_table(DI_Errors_Left_PHG_FNT)
# Significant effects: Age_Months

# Left PHG HND
DI_Errors_Left_PHG_HND <- polr(Diagonal_Errors_Five_Levels ~ Left_PHG_HND + Age_Months + Mean_FD +
                                 Child_Gender + Parent_Ed_Cont,
                               data = Listwise_dat,
                               method = "probit",
                               Hess = TRUE)

summary(DI_Errors_Left_PHG_HND)

DI_Errors_Left_PHG_HND_table <- get_polr_table(DI_Errors_Left_PHG_HND)
# Significant effects: Age_Months

# Left PHG HNI
DI_Errors_Left_PHG_HNI <- polr(Diagonal_Errors_Five_Levels ~ Left_PHG_HNI + Age_Months + Mean_FD +
                                 Child_Gender + Parent_Ed_Cont,
                               data = Listwise_dat,
                               method = "probit",
                               Hess = TRUE)

summary(DI_Errors_Left_PHG_HNI)

DI_Errors_Left_PHG_HNI_table <- get_polr_table(DI_Errors_Left_PHG_HNI)
# Significant effects: Age_Months


# Left PHG HNT
DI_Errors_Left_PHG_HNT <- polr(Diagonal_Errors_Five_Levels ~ Left_PHG_HNT + Age_Months + Mean_FD +
                                 Child_Gender + Parent_Ed_Cont,
                               data = Listwise_dat,
                               method = "probit",
                               Hess = TRUE)

summary(DI_Errors_Left_PHG_HNT)

DI_Errors_Left_PHG_HNT_table <- get_polr_table(DI_Errors_Left_PHG_HNT)
# Significant effects: HNT and Age_Months

# Left PHG RND
DI_Errors_Left_PHG_RND <- polr(Diagonal_Errors_Five_Levels ~ Left_PHG_RND + Age_Months + Mean_FD +
                                 Child_Gender + Parent_Ed_Cont,
                               data = Listwise_dat,
                               method = "probit",
                               Hess = TRUE)

summary(DI_Errors_Left_PHG_RND)

DI_Errors_Left_PHG_RND_table <- get_polr_table(DI_Errors_Left_PHG_RND)
# Significant effects: Age_Months


# Left PHG RNI
DI_Errors_Left_PHG_RNI <- polr(Diagonal_Errors_Five_Levels ~ Left_PHG_RNI + Age_Months + Mean_FD +
                                 Child_Gender + Parent_Ed_Cont,
                               data = Listwise_dat,
                               method = "probit",
                               Hess = TRUE)

summary(DI_Errors_Left_PHG_RNI)

DI_Errors_Left_PHG_RNI_table <- get_polr_table(DI_Errors_Left_PHG_RNI)
# Significant effects: RNI and Age_Months


# Left PHG RNT
DI_Errors_Left_PHG_RNT <- polr(Diagonal_Errors_Five_Levels ~ Left_PHG_RNT + Age_Months + Mean_FD +
                                 Child_Gender + Parent_Ed_Cont,
                               data = Listwise_dat,
                               method = "probit",
                               Hess = TRUE)

summary(DI_Errors_Left_PHG_RNT)

DI_Errors_Left_PHG_RNT_table <- get_polr_table(DI_Errors_Left_PHG_RNT)
# Significant effects: RNT and Age_Months

# Running Right PHG Geometric Models ------------------------------------------------
# Right PHG FNT
DI_Errors_Right_PHG_FNT <- polr(Diagonal_Errors_Five_Levels ~ Right_PHG_FNT + Age_Months + Mean_FD +
                                  Child_Gender + Parent_Ed_Cont,
                                data = Listwise_dat,
                                method = "probit",
                                Hess = TRUE)

summary(DI_Errors_Right_PHG_FNT)

DI_Errors_Right_PHG_FNT_table <- get_polr_table(DI_Errors_Right_PHG_FNT)
# Significant effects: Age_Months

# Right PHG HND
DI_Errors_Right_PHG_HND <- polr(Diagonal_Errors_Five_Levels ~ Right_PHG_HND + Age_Months + Mean_FD +
                                  Child_Gender + Parent_Ed_Cont,
                                data = Listwise_dat,
                                method = "probit",
                                Hess = TRUE)

summary(DI_Errors_Right_PHG_HND)

DI_Errors_Right_PHG_HND_table <- get_polr_table(DI_Errors_Right_PHG_HND)
# Significant effects: Age_Months

# Right PHG HNI
DI_Errors_Right_PHG_HNI <- polr(Diagonal_Errors_Five_Levels ~ Right_PHG_HNI + Age_Months + Mean_FD +
                                  Child_Gender + Parent_Ed_Cont,
                                data = Listwise_dat,
                                method = "probit",
                                Hess = TRUE)

summary(DI_Errors_Right_PHG_HNI)

DI_Errors_Right_PHG_HNI_table <- get_polr_table(DI_Errors_Right_PHG_HNI)
# Significant effects: HNI and Age_Months


# Right PHG HNT
DI_Errors_Right_PHG_HNT <- polr(Diagonal_Errors_Five_Levels ~ Right_PHG_HNT + Age_Months + Mean_FD +
                                  Child_Gender + Parent_Ed_Cont,
                                data = Listwise_dat,
                                method = "probit",
                                Hess = TRUE)

summary(DI_Errors_Right_PHG_HNT)

DI_Errors_Right_PHG_HNT_table <- get_polr_table(DI_Errors_Right_PHG_HNT)
# Significant effects: Age_Months

# Right PHG RND
DI_Errors_Right_PHG_RND <- polr(Diagonal_Errors_Five_Levels ~ Right_PHG_RND + Age_Months + Mean_FD +
                                  Child_Gender + Parent_Ed_Cont,
                                data = Listwise_dat,
                                method = "probit",
                                Hess = TRUE)

summary(DI_Errors_Right_PHG_RND)

DI_Errors_Right_PHG_RND_table <- get_polr_table(DI_Errors_Right_PHG_RND)
# Significant effects: Age_Months


# Right PHG RNI
DI_Errors_Right_PHG_RNI <- polr(Diagonal_Errors_Five_Levels ~ Right_PHG_RNI + Age_Months + Mean_FD +
                                  Child_Gender + Parent_Ed_Cont,
                                data = Listwise_dat,
                                method = "probit",
                                Hess = TRUE)

summary(DI_Errors_Right_PHG_RNI)

DI_Errors_Right_PHG_RNI_table <- get_polr_table(DI_Errors_Right_PHG_RNI)
# Significant effects: RNI and Age_Months


# Right PHG RNT
DI_Errors_Right_PHG_RNT <- polr(Diagonal_Errors_Five_Levels ~ Right_PHG_RNT + Age_Months + Mean_FD +
                                  Child_Gender + Parent_Ed_Cont,
                                data = Listwise_dat,
                                method = "probit",
                                Hess = TRUE)

summary(DI_Errors_Right_PHG_RNT)

DI_Errors_Right_PHG_RNT_table <- get_polr_table(DI_Errors_Right_PHG_RNT)
# Significant effects: RNT and Age_Months

# Testing Near Errors -----------------------------------------------
# LA FNT
Near_Errors_LA_FNT <- polr(Near_Errors_Three_Levels ~ LA_FNT + Age_Months + Mean_FD +
                             Child_Gender + Parent_Ed_Cont,
                           data = Listwise_dat,
                           method = "probit",
                           Hess = TRUE)

summary(Near_Errors_LA_FNT)

Near_Errors_LA_FNT_table <- get_polr_table(Near_Errors_LA_FNT)
# Significant effects: FNT and Age_Months

# LA HND
Near_Errors_LA_HND <- polr(Near_Errors_Three_Levels ~ LA_HND + Age_Months + Mean_FD +
                             Child_Gender + Parent_Ed_Cont,
                           data = Listwise_dat,
                           method = "probit",
                           Hess = TRUE)

summary(Near_Errors_LA_HND)

Near_Errors_LA_HND_table <- get_polr_table(Near_Errors_LA_HND)
# Significant effects: HND and Mean_FD

# LA HNI
Near_Errors_LA_HNI <- polr(Near_Errors_Three_Levels ~ LA_HNI + Age_Months + Mean_FD +
                             Child_Gender + Parent_Ed_Cont,
                           data = Listwise_dat,
                           method = "probit",
                           Hess = TRUE)

summary(Near_Errors_LA_HNI)

Near_Errors_LA_HNI_table <- get_polr_table(Near_Errors_LA_HNI)
# Significant effects: None


# LA HNT
Near_Errors_LA_HNT <- polr(Near_Errors_Three_Levels ~ LA_HNT + Age_Months + Mean_FD +
                             Child_Gender + Parent_Ed_Cont,
                           data = Listwise_dat,
                           method = "probit",
                           Hess = TRUE)

summary(Near_Errors_LA_HNT)

Near_Errors_LA_HNT_table <- get_polr_table(Near_Errors_LA_HNT)
# Significant effects: HNT

# LA RND
Near_Errors_LA_RND <- polr(Near_Errors_Three_Levels ~ LA_RND + Age_Months + Mean_FD +
                             Child_Gender + Parent_Ed_Cont,
                           data = Listwise_dat,
                           method = "probit",
                           Hess = TRUE)

summary(Near_Errors_LA_RND)

Near_Errors_LA_RND_table <- get_polr_table(Near_Errors_LA_RND)
# Significant effects: RND and Age_Months


# LA RNI
Near_Errors_LA_RNI <- polr(Near_Errors_Three_Levels ~ LA_RNI + Age_Months + Mean_FD +
                             Child_Gender + Parent_Ed_Cont,
                           data = Listwise_dat,
                           method = "probit",
                           Hess = TRUE)

summary(Near_Errors_LA_RNI)

Near_Errors_LA_RNI_table <- get_polr_table(Near_Errors_LA_RNI)
# Significant effects: None


# LA RNT
Near_Errors_LA_RNT <- polr(Near_Errors_Three_Levels ~ LA_RNT + Age_Months + Mean_FD +
                             Child_Gender + Parent_Ed_Cont,
                           data = Listwise_dat,
                           method = "probit",
                           Hess = TRUE)

summary(Near_Errors_LA_RNT)

Near_Errors_LA_RNT_table <- get_polr_table(Near_Errors_LA_RNT)
# Significant effects: RNT

# Running RA Geometric Models ------------------------------------------------
# RA FNT
Near_Errors_RA_FNT <- polr(Near_Errors_Three_Levels ~ RA_FNT + Age_Months + Mean_FD +
                             Child_Gender + Parent_Ed_Cont,
                           data = Listwise_dat,
                           method = "probit",
                           Hess = TRUE)

summary(Near_Errors_RA_FNT)

Near_Errors_RA_FNT_table <- get_polr_table(Near_Errors_RA_FNT)
# Significant effects: None

# RA HND
Near_Errors_RA_HND <- polr(Near_Errors_Three_Levels ~ RA_HND + Age_Months + Mean_FD +
                             Child_Gender + Parent_Ed_Cont,
                           data = Listwise_dat,
                           method = "probit",
                           Hess = TRUE)

summary(Near_Errors_RA_HND)

Near_Errors_RA_HND_table <- get_polr_table(Near_Errors_RA_HND)
# Significant effects: None

# RA HNI
Near_Errors_RA_HNI <- polr(Near_Errors_Three_Levels ~ RA_HNI + Age_Months + Mean_FD +
                             Child_Gender + Parent_Ed_Cont,
                           data = Listwise_dat,
                           method = "probit",
                           Hess = TRUE)

summary(Near_Errors_RA_HNI)

Near_Errors_RA_HNI_table <- get_polr_table(Near_Errors_RA_HNI)
# Significant effects: None


# RA HNT
Near_Errors_RA_HNT <- polr(Near_Errors_Three_Levels ~ RA_HNT + Age_Months + Mean_FD +
                             Child_Gender + Parent_Ed_Cont,
                           data = Listwise_dat,
                           method = "probit",
                           Hess = TRUE)

summary(Near_Errors_RA_HNT)

Near_Errors_RA_HNT_table <- get_polr_table(Near_Errors_RA_HNT)
# Significant effects: None

# RA RND
Near_Errors_RA_RND <- polr(Near_Errors_Three_Levels ~ RA_RND + Age_Months + Mean_FD +
                             Child_Gender + Parent_Ed_Cont,
                           data = Listwise_dat,
                           method = "probit",
                           Hess = TRUE)

summary(Near_Errors_RA_RND)

Near_Errors_RA_RND_table <- get_polr_table(Near_Errors_RA_RND)
# Significant effects: None


# RA RNI
Near_Errors_RA_RNI <- polr(Near_Errors_Three_Levels ~ RA_RNI + Age_Months + Mean_FD +
                             Child_Gender + Parent_Ed_Cont,
                           data = Listwise_dat,
                           method = "probit",
                           Hess = TRUE)

summary(Near_Errors_RA_RNI)

Near_Errors_RA_RNI_table <- get_polr_table(Near_Errors_RA_RNI)
# Significant effects: None


# RA RNT
Near_Errors_RA_RNT <- polr(Near_Errors_Three_Levels ~ RA_RNT + Age_Months + Mean_FD +
                             Child_Gender + Parent_Ed_Cont,
                           data = Listwise_dat,
                           method = "probit",
                           Hess = TRUE)

summary(Near_Errors_RA_RNT)

Near_Errors_RA_RNT_table <- get_polr_table(Near_Errors_RA_RNT)
# Significant effects: None

# Running LP Geometric Models ------------------------------------------------
# LP FNT
Near_Errors_LP_FNT <- polr(Near_Errors_Three_Levels ~ LP_FNT + Age_Months + Mean_FD +
                             Child_Gender + Parent_Ed_Cont,
                           data = Listwise_dat,
                           method = "probit",
                           Hess = TRUE)

summary(Near_Errors_LP_FNT)

Near_Errors_LP_FNT_table <- get_polr_table(Near_Errors_LP_FNT)
# Significant effects: FNT and Age_Months

# LP HND
Near_Errors_LP_HND <- polr(Near_Errors_Three_Levels ~ LP_HND + Age_Months + Mean_FD +
                             Child_Gender + Parent_Ed_Cont,
                           data = Listwise_dat,
                           method = "probit",
                           Hess = TRUE)

summary(Near_Errors_LP_HND)

Near_Errors_LP_HND_table <- get_polr_table(Near_Errors_LP_HND)
# Significant effects: None

# LP HNI
Near_Errors_LP_HNI <- polr(Near_Errors_Three_Levels ~ LP_HNI + Age_Months + Mean_FD +
                             Child_Gender + Parent_Ed_Cont,
                           data = Listwise_dat,
                           method = "probit",
                           Hess = TRUE)

summary(Near_Errors_LP_HNI)

Near_Errors_LP_HNI_table <- get_polr_table(Near_Errors_LP_HNI)
# Significant effects: None


# LP HNT
Near_Errors_LP_HNT <- polr(Near_Errors_Three_Levels ~ LP_HNT + Age_Months + Mean_FD +
                             Child_Gender + Parent_Ed_Cont,
                           data = Listwise_dat,
                           method = "probit",
                           Hess = TRUE)

summary(Near_Errors_LP_HNT)

Near_Errors_LP_HNT_table <- get_polr_table(Near_Errors_LP_HNT)
# Significant effects: None

# LP RND
Near_Errors_LP_RND <- polr(Near_Errors_Three_Levels ~ LP_RND + Age_Months + Mean_FD +
                             Child_Gender + Parent_Ed_Cont,
                           data = Listwise_dat,
                           method = "probit",
                           Hess = TRUE)

summary(Near_Errors_LP_RND)

Near_Errors_LP_RND_table <- get_polr_table(Near_Errors_LP_RND)
# Significant effects: RND and Age_Months


# LP RNI
Near_Errors_LP_RNI <- polr(Near_Errors_Three_Levels ~ LP_RNI + Age_Months + Mean_FD +
                             Child_Gender + Parent_Ed_Cont,
                           data = Listwise_dat,
                           method = "probit",
                           Hess = TRUE)

summary(Near_Errors_LP_RNI)

Near_Errors_LP_RNI_table <- get_polr_table(Near_Errors_LP_RNI)
# Significant effects: None


# LP RNT
Near_Errors_LP_RNT <- polr(Near_Errors_Three_Levels ~ LP_RNT + Age_Months + Mean_FD +
                             Child_Gender + Parent_Ed_Cont,
                           data = Listwise_dat,
                           method = "probit",
                           Hess = TRUE)

summary(Near_Errors_LP_RNT)

Near_Errors_LP_RNT_table <- get_polr_table(Near_Errors_LP_RNT)
# Significant effects: None

# Running RP Geometric Models ------------------------------------------------
# RP FNT
Near_Errors_RP_FNT <- polr(Near_Errors_Three_Levels ~ RP_FNT + Age_Months + Mean_FD +
                             Child_Gender + Parent_Ed_Cont,
                           data = Listwise_dat,
                           method = "probit",
                           Hess = TRUE)

summary(Near_Errors_RP_FNT)

Near_Errors_RP_FNT_table <- get_polr_table(Near_Errors_RP_FNT)
# Significant effects: None

# RP HND
Near_Errors_RP_HND <- polr(Near_Errors_Three_Levels ~ RP_HND + Age_Months + Mean_FD +
                             Child_Gender + Parent_Ed_Cont,
                           data = Listwise_dat,
                           method = "probit",
                           Hess = TRUE)

summary(Near_Errors_RP_HND)

Near_Errors_RP_HND_table <- get_polr_table(Near_Errors_RP_HND)
# Significant effects: None

# RP HNI
Near_Errors_RP_HNI <- polr(Near_Errors_Three_Levels ~ RP_HNI + Age_Months + Mean_FD +
                             Child_Gender + Parent_Ed_Cont,
                           data = Listwise_dat,
                           method = "probit",
                           Hess = TRUE)

summary(Near_Errors_RP_HNI)

Near_Errors_RP_HNI_table <- get_polr_table(Near_Errors_RP_HNI)
# Significant effects: None


# RP HNT
Near_Errors_RP_HNT <- polr(Near_Errors_Three_Levels ~ RP_HNT + Age_Months + Mean_FD +
                             Child_Gender + Parent_Ed_Cont,
                           data = Listwise_dat,
                           method = "probit",
                           Hess = TRUE)

summary(Near_Errors_RP_HNT)

Near_Errors_RP_HNT_table <- get_polr_table(Near_Errors_RP_HNT)
# Significant effects: None

# RP RND
Near_Errors_RP_RND <- polr(Near_Errors_Three_Levels ~ RP_RND + Age_Months + Mean_FD +
                             Child_Gender + Parent_Ed_Cont,
                           data = Listwise_dat,
                           method = "probit",
                           Hess = TRUE)

summary(Near_Errors_RP_RND)

Near_Errors_RP_RND_table <- get_polr_table(Near_Errors_RP_RND)
# Significant effects: None


# RP RNI
Near_Errors_RP_RNI <- polr(Near_Errors_Three_Levels ~ RP_RNI + Age_Months + Mean_FD +
                             Child_Gender + Parent_Ed_Cont,
                           data = Listwise_dat,
                           method = "probit",
                           Hess = TRUE)

summary(Near_Errors_RP_RNI)

Near_Errors_RP_RNI_table <- get_polr_table(Near_Errors_RP_RNI)
# Significant effects: None


# RP RNT
Near_Errors_RP_RNT <- polr(Near_Errors_Three_Levels ~ RP_RNT + Age_Months + Mean_FD +
                             Child_Gender + Parent_Ed_Cont,
                           data = Listwise_dat,
                           method = "probit",
                           Hess = TRUE)

summary(Near_Errors_RP_RNT)

Near_Errors_RP_RNT_table <- get_polr_table(Near_Errors_RP_RNT)
# Significant effects: None

# Running Left RSC Geometric Models ------------------------------------------------
# Left RSC FNT
Near_Errors_Left_RSC_FNT <- polr(Near_Errors_Three_Levels ~ Left_RSC_FNT + Age_Months + Mean_FD +
                                   Child_Gender + Parent_Ed_Cont,
                                 data = Listwise_dat,
                                 method = "probit",
                                 Hess = TRUE)

summary(Near_Errors_Left_RSC_FNT)

Near_Errors_Left_RSC_FNT_table <- get_polr_table(Near_Errors_Left_RSC_FNT)
# Significant effects: None

# Left RSC HND
Near_Errors_Left_RSC_HND <- polr(Near_Errors_Three_Levels ~ Left_RSC_HND + Age_Months + Mean_FD +
                                   Child_Gender + Parent_Ed_Cont,
                                 data = Listwise_dat,
                                 method = "probit",
                                 Hess = TRUE)

summary(Near_Errors_Left_RSC_HND)

Near_Errors_Left_RSC_HND_table <- get_polr_table(Near_Errors_Left_RSC_HND)
# Significant effects: None

# Left RSC HNI
Near_Errors_Left_RSC_HNI <- polr(Near_Errors_Three_Levels ~ Left_RSC_HNI + Age_Months + Mean_FD +
                                   Child_Gender + Parent_Ed_Cont,
                                 data = Listwise_dat,
                                 method = "probit",
                                 Hess = TRUE)

summary(Near_Errors_Left_RSC_HNI)

Near_Errors_Left_RSC_HNI_table <- get_polr_table(Near_Errors_Left_RSC_HNI)
# Significant effects: HNI


# Left RSC HNT
Near_Errors_Left_RSC_HNT <- polr(Near_Errors_Three_Levels ~ Left_RSC_HNT + Age_Months + Mean_FD +
                                   Child_Gender + Parent_Ed_Cont,
                                 data = Listwise_dat,
                                 method = "probit",
                                 Hess = TRUE)

summary(Near_Errors_Left_RSC_HNT)

Near_Errors_Left_RSC_HNT_table <- get_polr_table(Near_Errors_Left_RSC_HNT)
# Significant effects: HNT

# Left RSC RND
Near_Errors_Left_RSC_RND <- polr(Near_Errors_Three_Levels ~ Left_RSC_RND + Age_Months + Mean_FD +
                                   Child_Gender + Parent_Ed_Cont,
                                 data = Listwise_dat,
                                 method = "probit",
                                 Hess = TRUE)

summary(Near_Errors_Left_RSC_RND)

Near_Errors_Left_RSC_RND_table <- get_polr_table(Near_Errors_Left_RSC_RND)
# Significant effects: None


# Left RSC RNI
Near_Errors_Left_RSC_RNI <- polr(Near_Errors_Three_Levels ~ Left_RSC_RNI + Age_Months + Mean_FD +
                                   Child_Gender + Parent_Ed_Cont,
                                 data = Listwise_dat,
                                 method = "probit",
                                 Hess = TRUE)

summary(Near_Errors_Left_RSC_RNI)

Near_Errors_Left_RSC_RNI_table <- get_polr_table(Near_Errors_Left_RSC_RNI)
# Significant effects: None


# Left RSC RNT
Near_Errors_Left_RSC_RNT <- polr(Near_Errors_Three_Levels ~ Left_RSC_RNT + Age_Months + Mean_FD +
                                   Child_Gender + Parent_Ed_Cont,
                                 data = Listwise_dat,
                                 method = "probit",
                                 Hess = TRUE)

summary(Near_Errors_Left_RSC_RNT)

Near_Errors_Left_RSC_RNT_table <- get_polr_table(Near_Errors_Left_RSC_RNT)
# Significant effects: None

# Running Right RSC Geometric Models ------------------------------------------------
# Right RSC FNT
Near_Errors_Right_RSC_FNT <- polr(Near_Errors_Three_Levels ~ Right_RSC_FNT + Age_Months + Mean_FD +
                                    Child_Gender + Parent_Ed_Cont,
                                  data = Listwise_dat,
                                  method = "probit",
                                  Hess = TRUE)

summary(Near_Errors_Right_RSC_FNT)

Near_Errors_Right_RSC_FNT_table <- get_polr_table(Near_Errors_Right_RSC_FNT)
# Significant effects: None

# Right RSC HND
Near_Errors_Right_RSC_HND <- polr(Near_Errors_Three_Levels ~ Right_RSC_HND + Age_Months + Mean_FD +
                                    Child_Gender + Parent_Ed_Cont,
                                  data = Listwise_dat,
                                  method = "probit",
                                  Hess = TRUE)

summary(Near_Errors_Right_RSC_HND)

Near_Errors_Right_RSC_HND_table <- get_polr_table(Near_Errors_Right_RSC_HND)
# Significant effects: None

# Right RSC HNI
Near_Errors_Right_RSC_HNI <- polr(Near_Errors_Three_Levels ~ Right_RSC_HNI + Age_Months + Mean_FD +
                                    Child_Gender + Parent_Ed_Cont,
                                  data = Listwise_dat,
                                  method = "probit",
                                  Hess = TRUE)

summary(Near_Errors_Right_RSC_HNI)

Near_Errors_Right_RSC_HNI_table <- get_polr_table(Near_Errors_Right_RSC_HNI)
# Significant effects: None


# Right RSC HNT
Near_Errors_Right_RSC_HNT <- polr(Near_Errors_Three_Levels ~ Right_RSC_HNT + Age_Months + Mean_FD +
                                    Child_Gender + Parent_Ed_Cont,
                                  data = Listwise_dat,
                                  method = "probit",
                                  Hess = TRUE)

summary(Near_Errors_Right_RSC_HNT)

Near_Errors_Right_RSC_HNT_table <- get_polr_table(Near_Errors_Right_RSC_HNT)
# Significant effects: None

# Right RSC RND
Near_Errors_Right_RSC_RND <- polr(Near_Errors_Three_Levels ~ Right_RSC_RND + Age_Months + Mean_FD +
                                    Child_Gender + Parent_Ed_Cont,
                                  data = Listwise_dat,
                                  method = "probit",
                                  Hess = TRUE)

summary(Near_Errors_Right_RSC_RND)

Near_Errors_Right_RSC_RND_table <- get_polr_table(Near_Errors_Right_RSC_RND)
# Significant effects: None


# Right RSC RNI
Near_Errors_Right_RSC_RNI <- polr(Near_Errors_Three_Levels ~ Right_RSC_RNI + Age_Months + Mean_FD +
                                    Child_Gender + Parent_Ed_Cont,
                                  data = Listwise_dat,
                                  method = "probit",
                                  Hess = TRUE)

summary(Near_Errors_Right_RSC_RNI)

Near_Errors_Right_RSC_RNI_table <- get_polr_table(Near_Errors_Right_RSC_RNI)
# Significant effects: None


# Right RSC RNT
Near_Errors_Right_RSC_RNT <- polr(Near_Errors_Three_Levels ~ Right_RSC_RNT + Age_Months + Mean_FD +
                                    Child_Gender + Parent_Ed_Cont,
                                  data = Listwise_dat,
                                  method = "probit",
                                  Hess = TRUE)

summary(Near_Errors_Right_RSC_RNT)

Near_Errors_Right_RSC_RNT_table <- get_polr_table(Near_Errors_Right_RSC_RNT)
# Significant effects: None

# Running Left PHG Geometric Models ------------------------------------------------
# Left PHG FNT
Near_Errors_Left_PHG_FNT <- polr(Near_Errors_Three_Levels ~ Left_PHG_FNT + Age_Months + Mean_FD +
                                   Child_Gender + Parent_Ed_Cont,
                                 data = Listwise_dat,
                                 method = "probit",
                                 Hess = TRUE)

summary(Near_Errors_Left_PHG_FNT)

Near_Errors_Left_PHG_FNT_table <- get_polr_table(Near_Errors_Left_PHG_FNT)
# Significant effects: None

# Left PHG HND
Near_Errors_Left_PHG_HND <- polr(Near_Errors_Three_Levels ~ Left_PHG_HND + Age_Months + Mean_FD +
                                   Child_Gender + Parent_Ed_Cont,
                                 data = Listwise_dat,
                                 method = "probit",
                                 Hess = TRUE)

summary(Near_Errors_Left_PHG_HND)

Near_Errors_Left_PHG_HND_table <- get_polr_table(Near_Errors_Left_PHG_HND)
# Significant effects: None

# Left PHG HNI
Near_Errors_Left_PHG_HNI <- polr(Near_Errors_Three_Levels ~ Left_PHG_HNI + Age_Months + Mean_FD +
                                   Child_Gender + Parent_Ed_Cont,
                                 data = Listwise_dat,
                                 method = "probit",
                                 Hess = TRUE)

summary(Near_Errors_Left_PHG_HNI)

Near_Errors_Left_PHG_HNI_table <- get_polr_table(Near_Errors_Left_PHG_HNI)
# Significant effects: HNI (borderline)


# Left PHG HNT
Near_Errors_Left_PHG_HNT <- polr(Near_Errors_Three_Levels ~ Left_PHG_HNT + Age_Months + Mean_FD +
                                   Child_Gender + Parent_Ed_Cont,
                                 data = Listwise_dat,
                                 method = "probit",
                                 Hess = TRUE)

summary(Near_Errors_Left_PHG_HNT)

Near_Errors_Left_PHG_HNT_table <- get_polr_table(Near_Errors_Left_PHG_HNT)
# Significant effects: HNT (borderline)

# Left PHG RND
Near_Errors_Left_PHG_RND <- polr(Near_Errors_Three_Levels ~ Left_PHG_RND + Age_Months + Mean_FD +
                                   Child_Gender + Parent_Ed_Cont,
                                 data = Listwise_dat,
                                 method = "probit",
                                 Hess = TRUE)

summary(Near_Errors_Left_PHG_RND)

Near_Errors_Left_PHG_RND_table <- get_polr_table(Near_Errors_Left_PHG_RND)
# Significant effects: None


# Left PHG RNI
Near_Errors_Left_PHG_RNI <- polr(Near_Errors_Three_Levels ~ Left_PHG_RNI + Age_Months + Mean_FD +
                                   Child_Gender + Parent_Ed_Cont,
                                 data = Listwise_dat,
                                 method = "probit",
                                 Hess = TRUE)

summary(Near_Errors_Left_PHG_RNI)

Near_Errors_Left_PHG_RNI_table <- get_polr_table(Near_Errors_Left_PHG_RNI)
# Significant effects: None


# Left PHG RNT
Near_Errors_Left_PHG_RNT <- polr(Near_Errors_Three_Levels ~ Left_PHG_RNT + Age_Months + Mean_FD +
                                   Child_Gender + Parent_Ed_Cont,
                                 data = Listwise_dat,
                                 method = "probit",
                                 Hess = TRUE)

summary(Near_Errors_Left_PHG_RNT)

Near_Errors_Left_PHG_RNT_table <- get_polr_table(Near_Errors_Left_PHG_RNT)
# Significant effects: None

# Running Right PHG Geometric Models ------------------------------------------------
# Right PHG FNT
Near_Errors_Right_PHG_FNT <- polr(Near_Errors_Three_Levels ~ Right_PHG_FNT + Age_Months + Mean_FD +
                                    Child_Gender + Parent_Ed_Cont,
                                  data = Listwise_dat,
                                  method = "probit",
                                  Hess = TRUE)

summary(Near_Errors_Right_PHG_FNT)

Near_Errors_Right_PHG_FNT_table <- get_polr_table(Near_Errors_Right_PHG_FNT)
# Significant effects: None

# Right PHG HND
Near_Errors_Right_PHG_HND <- polr(Near_Errors_Three_Levels ~ Right_PHG_HND + Age_Months + Mean_FD +
                                    Child_Gender + Parent_Ed_Cont,
                                  data = Listwise_dat,
                                  method = "probit",
                                  Hess = TRUE)

summary(Near_Errors_Right_PHG_HND)

Near_Errors_Right_PHG_HND_table <- get_polr_table(Near_Errors_Right_PHG_HND)
# Significant effects: None

# Right PHG HNI
Near_Errors_Right_PHG_HNI <- polr(Near_Errors_Three_Levels ~ Right_PHG_HNI + Age_Months + Mean_FD +
                                    Child_Gender + Parent_Ed_Cont,
                                  data = Listwise_dat,
                                  method = "probit",
                                  Hess = TRUE)

summary(Near_Errors_Right_PHG_HNI)

Near_Errors_Right_PHG_HNI_table <- get_polr_table(Near_Errors_Right_PHG_HNI)
# Significant effects: None


# Right PHG HNT
Near_Errors_Right_PHG_HNT <- polr(Near_Errors_Three_Levels ~ Right_PHG_HNT + Age_Months + Mean_FD +
                                    Child_Gender + Parent_Ed_Cont,
                                  data = Listwise_dat,
                                  method = "probit",
                                  Hess = TRUE)

summary(Near_Errors_Right_PHG_HNT)

Near_Errors_Right_PHG_HNT_table <- get_polr_table(Near_Errors_Right_PHG_HNT)
# Significant effects: None

# Right PHG RND
Near_Errors_Right_PHG_RND <- polr(Near_Errors_Three_Levels ~ Right_PHG_RND + Age_Months + Mean_FD +
                                    Child_Gender + Parent_Ed_Cont,
                                  data = Listwise_dat,
                                  method = "probit",
                                  Hess = TRUE)

summary(Near_Errors_Right_PHG_RND)

Near_Errors_Right_PHG_RND_table <- get_polr_table(Near_Errors_Right_PHG_RND)
# Significant effects: None


# Right PHG RNI
Near_Errors_Right_PHG_RNI <- polr(Near_Errors_Three_Levels ~ Right_PHG_RNI + Age_Months + Mean_FD +
                                    Child_Gender + Parent_Ed_Cont,
                                  data = Listwise_dat,
                                  method = "probit",
                                  Hess = TRUE)

summary(Near_Errors_Right_PHG_RNI)

Near_Errors_Right_PHG_RNI_table <- get_polr_table(Near_Errors_Right_PHG_RNI)
# Significant effects: None


# Right PHG RNT
Near_Errors_Right_PHG_RNT <- polr(Near_Errors_Three_Levels ~ Right_PHG_RNT + Age_Months + Mean_FD +
                                    Child_Gender + Parent_Ed_Cont,
                                  data = Listwise_dat,
                                  method = "probit",
                                  Hess = TRUE)

summary(Near_Errors_Right_PHG_RNT)

Near_Errors_Right_PHG_RNT_table <- get_polr_table(Near_Errors_Right_PHG_RNT)
# Significant effects: None

# Testing Far Errors -----------------------------------------------
# LA FNT
Far_Errors_LA_FNT <- polr(Far_Errors_Three_Levels ~ LA_FNT + Age_Months + Mean_FD +
                            Child_Gender + Parent_Ed_Cont,
                          data = Listwise_dat,
                          method = "probit",
                          Hess = TRUE)

summary(Far_Errors_LA_FNT)

Far_Errors_LA_FNT_table <- get_polr_table(Far_Errors_LA_FNT)
# Significant effects: FNT

# LA HND
Far_Errors_LA_HND <- polr(Far_Errors_Three_Levels ~ LA_HND + Age_Months + Mean_FD +
                            Child_Gender + Parent_Ed_Cont,
                          data = Listwise_dat,
                          method = "probit",
                          Hess = TRUE)

summary(Far_Errors_LA_HND)

Far_Errors_LA_HND_table <- get_polr_table(Far_Errors_LA_HND)
# Significant effects: None

# LA HNI
Far_Errors_LA_HNI <- polr(Far_Errors_Three_Levels ~ LA_HNI + Age_Months + Mean_FD +
                            Child_Gender + Parent_Ed_Cont,
                          data = Listwise_dat,
                          method = "probit",
                          Hess = TRUE)

summary(Far_Errors_LA_HNI)

Far_Errors_LA_HNI_table <- get_polr_table(Far_Errors_LA_HNI)
# Significant effects: HNI


# LA HNT
Far_Errors_LA_HNT <- polr(Far_Errors_Three_Levels ~ LA_HNT + Age_Months + Mean_FD +
                            Child_Gender + Parent_Ed_Cont,
                          data = Listwise_dat,
                          method = "probit",
                          Hess = TRUE)

summary(Far_Errors_LA_HNT)

Far_Errors_LA_HNT_table <- get_polr_table(Far_Errors_LA_HNT)
# Significant effects: HNT

# LA RND
Far_Errors_LA_RND <- polr(Far_Errors_Three_Levels ~ LA_RND + Age_Months + Mean_FD +
                            Child_Gender + Parent_Ed_Cont,
                          data = Listwise_dat,
                          method = "probit",
                          Hess = TRUE)

summary(Far_Errors_LA_RND)

Far_Errors_LA_RND_table <- get_polr_table(Far_Errors_LA_RND)
# Significant effects: None


# LA RNI
Far_Errors_LA_RNI <- polr(Far_Errors_Three_Levels ~ LA_RNI + Age_Months + Mean_FD +
                            Child_Gender + Parent_Ed_Cont,
                          data = Listwise_dat,
                          method = "probit",
                          Hess = TRUE)

summary(Far_Errors_LA_RNI)

Far_Errors_LA_RNI_table <- get_polr_table(Far_Errors_LA_RNI)
# Significant effects: None


# LA RNT
Far_Errors_LA_RNT <- polr(Far_Errors_Three_Levels ~ LA_RNT + Age_Months + Mean_FD +
                            Child_Gender + Parent_Ed_Cont,
                          data = Listwise_dat,
                          method = "probit",
                          Hess = TRUE)

summary(Far_Errors_LA_RNT)

Far_Errors_LA_RNT_table <- get_polr_table(Far_Errors_LA_RNT)
# Significant effects: None

# Running RA Geometric Models ------------------------------------------------
# RA FNT
Far_Errors_RA_FNT <- polr(Far_Errors_Three_Levels ~ RA_FNT + Age_Months + Mean_FD +
                            Child_Gender + Parent_Ed_Cont,
                          data = Listwise_dat,
                          method = "probit",
                          Hess = TRUE)

summary(Far_Errors_RA_FNT)

Far_Errors_RA_FNT_table <- get_polr_table(Far_Errors_RA_FNT)
# Significant effects: FNT

# RA HND
Far_Errors_RA_HND <- polr(Far_Errors_Three_Levels ~ RA_HND + Age_Months + Mean_FD +
                            Child_Gender + Parent_Ed_Cont,
                          data = Listwise_dat,
                          method = "probit",
                          Hess = TRUE)

summary(Far_Errors_RA_HND)

Far_Errors_RA_HND_table <- get_polr_table(Far_Errors_RA_HND)
# Significant effects: None

# RA HNI
Far_Errors_RA_HNI <- polr(Far_Errors_Three_Levels ~ RA_HNI + Age_Months + Mean_FD +
                            Child_Gender + Parent_Ed_Cont,
                          data = Listwise_dat,
                          method = "probit",
                          Hess = TRUE)

summary(Far_Errors_RA_HNI)

Far_Errors_RA_HNI_table <- get_polr_table(Far_Errors_RA_HNI)
# Significant effects: HNT


# RA HNT
Far_Errors_RA_HNT <- polr(Far_Errors_Three_Levels ~ RA_HNT + Age_Months + Mean_FD +
                            Child_Gender + Parent_Ed_Cont,
                          data = Listwise_dat,
                          method = "probit",
                          Hess = TRUE)

summary(Far_Errors_RA_HNT)

Far_Errors_RA_HNT_table <- get_polr_table(Far_Errors_RA_HNT)
# Significant effects: HNT

# RA RND
Far_Errors_RA_RND <- polr(Far_Errors_Three_Levels ~ RA_RND + Age_Months + Mean_FD +
                            Child_Gender + Parent_Ed_Cont,
                          data = Listwise_dat,
                          method = "probit",
                          Hess = TRUE)

summary(Far_Errors_RA_RND)

Far_Errors_RA_RND_table <- get_polr_table(Far_Errors_RA_RND)
# Significant effects: None


# RA RNI
Far_Errors_RA_RNI <- polr(Far_Errors_Three_Levels ~ RA_RNI + Age_Months + Mean_FD +
                            Child_Gender + Parent_Ed_Cont,
                          data = Listwise_dat,
                          method = "probit",
                          Hess = TRUE)

summary(Far_Errors_RA_RNI)

Far_Errors_RA_RNI_table <- get_polr_table(Far_Errors_RA_RNI)
# Significant effects: None


# RA RNT
Far_Errors_RA_RNT <- polr(Far_Errors_Three_Levels ~ RA_RNT + Age_Months + Mean_FD +
                            Child_Gender + Parent_Ed_Cont,
                          data = Listwise_dat,
                          method = "probit",
                          Hess = TRUE)

summary(Far_Errors_RA_RNT)

Far_Errors_RA_RNT_table <- get_polr_table(Far_Errors_RA_RNT)
# Significant effects: None

# Running LP Geometric Models ------------------------------------------------
# LP FNT
Far_Errors_LP_FNT <- polr(Far_Errors_Three_Levels ~ LP_FNT + Age_Months + Mean_FD +
                            Child_Gender + Parent_Ed_Cont,
                          data = Listwise_dat,
                          method = "probit",
                          Hess = TRUE)

summary(Far_Errors_LP_FNT)

Far_Errors_LP_FNT_table <- get_polr_table(Far_Errors_LP_FNT)
# Significant effects: FNT

# LP HND
Far_Errors_LP_HND <- polr(Far_Errors_Three_Levels ~ LP_HND + Age_Months + Mean_FD +
                            Child_Gender + Parent_Ed_Cont,
                          data = Listwise_dat,
                          method = "probit",
                          Hess = TRUE)

summary(Far_Errors_LP_HND)

Far_Errors_LP_HND_table <- get_polr_table(Far_Errors_LP_HND)
# Significant effects: None

# LP HNI
Far_Errors_LP_HNI <- polr(Far_Errors_Three_Levels ~ LP_HNI + Age_Months + Mean_FD +
                            Child_Gender + Parent_Ed_Cont,
                          data = Listwise_dat,
                          method = "probit",
                          Hess = TRUE)

summary(Far_Errors_LP_HNI)

Far_Errors_LP_HNI_table <- get_polr_table(Far_Errors_LP_HNI)
# Significant effects: HNI


# LP HNT
Far_Errors_LP_HNT <- polr(Far_Errors_Three_Levels ~ LP_HNT + Age_Months + Mean_FD +
                            Child_Gender + Parent_Ed_Cont,
                          data = Listwise_dat,
                          method = "probit",
                          Hess = TRUE)

summary(Far_Errors_LP_HNT)

Far_Errors_LP_HNT_table <- get_polr_table(Far_Errors_LP_HNT)
# Significant effects: HNT

# LP RND
Far_Errors_LP_RND <- polr(Far_Errors_Three_Levels ~ LP_RND + Age_Months + Mean_FD +
                            Child_Gender + Parent_Ed_Cont,
                          data = Listwise_dat,
                          method = "probit",
                          Hess = TRUE)

summary(Far_Errors_LP_RND)

Far_Errors_LP_RND_table <- get_polr_table(Far_Errors_LP_RND)
# Significant effects: None


# LP RNI
Far_Errors_LP_RNI <- polr(Far_Errors_Three_Levels ~ LP_RNI + Age_Months + Mean_FD +
                            Child_Gender + Parent_Ed_Cont,
                          data = Listwise_dat,
                          method = "probit",
                          Hess = TRUE)

summary(Far_Errors_LP_RNI)

Far_Errors_LP_RNI_table <- get_polr_table(Far_Errors_LP_RNI)
# Significant effects: None


# LP RNT
Far_Errors_LP_RNT <- polr(Far_Errors_Three_Levels ~ LP_RNT + Age_Months + Mean_FD +
                            Child_Gender + Parent_Ed_Cont,
                          data = Listwise_dat,
                          method = "probit",
                          Hess = TRUE)

summary(Far_Errors_LP_RNT)

Far_Errors_LP_RNT_table <- get_polr_table(Far_Errors_LP_RNT)
# Significant effects: None

# Running RP Geometric Models ------------------------------------------------
# RP FNT
Far_Errors_RP_FNT <- polr(Far_Errors_Three_Levels ~ RP_FNT + Age_Months + Mean_FD +
                            Child_Gender + Parent_Ed_Cont,
                          data = Listwise_dat,
                          method = "probit",
                          Hess = TRUE)

summary(Far_Errors_RP_FNT)

Far_Errors_RP_FNT_table <- get_polr_table(Far_Errors_RP_FNT)
# Significant effects: None

# RP HND
Far_Errors_RP_HND <- polr(Far_Errors_Three_Levels ~ RP_HND + Age_Months + Mean_FD +
                            Child_Gender + Parent_Ed_Cont,
                          data = Listwise_dat,
                          method = "probit",
                          Hess = TRUE)

summary(Far_Errors_RP_HND)

Far_Errors_RP_HND_table <- get_polr_table(Far_Errors_RP_HND)
# Significant effects: None

# RP HNI
Far_Errors_RP_HNI <- polr(Far_Errors_Three_Levels ~ RP_HNI + Age_Months + Mean_FD +
                            Child_Gender + Parent_Ed_Cont,
                          data = Listwise_dat,
                          method = "probit",
                          Hess = TRUE)

summary(Far_Errors_RP_HNI)

Far_Errors_RP_HNI_table <- get_polr_table(Far_Errors_RP_HNI)
# Significant effects: HNI


# RP HNT
Far_Errors_RP_HNT <- polr(Far_Errors_Three_Levels ~ RP_HNT + Age_Months + Mean_FD +
                            Child_Gender + Parent_Ed_Cont,
                          data = Listwise_dat,
                          method = "probit",
                          Hess = TRUE)

summary(Far_Errors_RP_HNT)

Far_Errors_RP_HNT_table <- get_polr_table(Far_Errors_RP_HNT)
# Significant effects: HNT

# RP RND
Far_Errors_RP_RND <- polr(Far_Errors_Three_Levels ~ RP_RND + Age_Months + Mean_FD +
                            Child_Gender + Parent_Ed_Cont,
                          data = Listwise_dat,
                          method = "probit",
                          Hess = TRUE)

summary(Far_Errors_RP_RND)

Far_Errors_RP_RND_table <- get_polr_table(Far_Errors_RP_RND)
# Significant effects: None


# RP RNI
Far_Errors_RP_RNI <- polr(Far_Errors_Three_Levels ~ RP_RNI + Age_Months + Mean_FD +
                            Child_Gender + Parent_Ed_Cont,
                          data = Listwise_dat,
                          method = "probit",
                          Hess = TRUE)

summary(Far_Errors_RP_RNI)

Far_Errors_RP_RNI_table <- get_polr_table(Far_Errors_RP_RNI)
# Significant effects: RNI


# RP RNT
Far_Errors_RP_RNT <- polr(Far_Errors_Three_Levels ~ RP_RNT + Age_Months + Mean_FD +
                            Child_Gender + Parent_Ed_Cont,
                          data = Listwise_dat,
                          method = "probit",
                          Hess = TRUE)

summary(Far_Errors_RP_RNT)

Far_Errors_RP_RNT_table <- get_polr_table(Far_Errors_RP_RNT)
# Significant effects: None

# Running Left RSC Geometric Models ------------------------------------------------
# Left RSC FNT
Far_Errors_Left_RSC_FNT <- polr(Far_Errors_Three_Levels ~ Left_RSC_FNT + Age_Months + Mean_FD +
                                  Child_Gender + Parent_Ed_Cont,
                                data = Listwise_dat,
                                method = "probit",
                                Hess = TRUE)

summary(Far_Errors_Left_RSC_FNT)

Far_Errors_Left_RSC_FNT_table <- get_polr_table(Far_Errors_Left_RSC_FNT)
# Significant effects: None

# Left RSC HND
Far_Errors_Left_RSC_HND <- polr(Far_Errors_Three_Levels ~ Left_RSC_HND + Age_Months + Mean_FD +
                                  Child_Gender + Parent_Ed_Cont,
                                data = Listwise_dat,
                                method = "probit",
                                Hess = TRUE)

summary(Far_Errors_Left_RSC_HND)

Far_Errors_Left_RSC_HND_table <- get_polr_table(Far_Errors_Left_RSC_HND)
# Significant effects: HND

# Left RSC HNI
Far_Errors_Left_RSC_HNI <- polr(Far_Errors_Three_Levels ~ Left_RSC_HNI + Age_Months + Mean_FD +
                                  Child_Gender + Parent_Ed_Cont,
                                data = Listwise_dat,
                                method = "probit",
                                Hess = TRUE)

summary(Far_Errors_Left_RSC_HNI)

Far_Errors_Left_RSC_HNI_table <- get_polr_table(Far_Errors_Left_RSC_HNI)
# Significant effects: HNI


# Left RSC HNT
Far_Errors_Left_RSC_HNT <- polr(Far_Errors_Three_Levels ~ Left_RSC_HNT + Age_Months + Mean_FD +
                                  Child_Gender + Parent_Ed_Cont,
                                data = Listwise_dat,
                                method = "probit",
                                Hess = TRUE)

summary(Far_Errors_Left_RSC_HNT)

Far_Errors_Left_RSC_HNT_table <- get_polr_table(Far_Errors_Left_RSC_HNT)
# Significant effects: HNT

# Left RSC RND
Far_Errors_Left_RSC_RND <- polr(Far_Errors_Three_Levels ~ Left_RSC_RND + Age_Months + Mean_FD +
                                  Child_Gender + Parent_Ed_Cont,
                                data = Listwise_dat,
                                method = "probit",
                                Hess = TRUE)

summary(Far_Errors_Left_RSC_RND)

Far_Errors_Left_RSC_RND_table <- get_polr_table(Far_Errors_Left_RSC_RND)
# Significant effects: RND


# Left RSC RNI
Far_Errors_Left_RSC_RNI <- polr(Far_Errors_Three_Levels ~ Left_RSC_RNI + Age_Months + Mean_FD +
                                  Child_Gender + Parent_Ed_Cont,
                                data = Listwise_dat,
                                method = "probit",
                                Hess = TRUE)

summary(Far_Errors_Left_RSC_RNI)

Far_Errors_Left_RSC_RNI_table <- get_polr_table(Far_Errors_Left_RSC_RNI)
# Significant effects: None


# Left RSC RNT
Far_Errors_Left_RSC_RNT <- polr(Far_Errors_Three_Levels ~ Left_RSC_RNT + Age_Months + Mean_FD +
                                  Child_Gender + Parent_Ed_Cont,
                                data = Listwise_dat,
                                method = "probit",
                                Hess = TRUE)

summary(Far_Errors_Left_RSC_RNT)

Far_Errors_Left_RSC_RNT_table <- get_polr_table(Far_Errors_Left_RSC_RNT)
# Significant effects: None

# Running Right RSC Geometric Models ------------------------------------------------
# Right RSC FNT
Far_Errors_Right_RSC_FNT <- polr(Far_Errors_Three_Levels ~ Right_RSC_FNT + Age_Months + Mean_FD +
                                   Child_Gender + Parent_Ed_Cont,
                                 data = Listwise_dat,
                                 method = "probit",
                                 Hess = TRUE)

summary(Far_Errors_Right_RSC_FNT)

Far_Errors_Right_RSC_FNT_table <- get_polr_table(Far_Errors_Right_RSC_FNT)
# Significant effects: None

# Right RSC HND
Far_Errors_Right_RSC_HND <- polr(Far_Errors_Three_Levels ~ Right_RSC_HND + Age_Months + Mean_FD +
                                   Child_Gender + Parent_Ed_Cont,
                                 data = Listwise_dat,
                                 method = "probit",
                                 Hess = TRUE)

summary(Far_Errors_Right_RSC_HND)

Far_Errors_Right_RSC_HND_table <- get_polr_table(Far_Errors_Right_RSC_HND)
# Significant effects: HND

# Right RSC HNI
Far_Errors_Right_RSC_HNI <- polr(Far_Errors_Three_Levels ~ Right_RSC_HNI + Age_Months + Mean_FD +
                                   Child_Gender + Parent_Ed_Cont,
                                 data = Listwise_dat,
                                 method = "probit",
                                 Hess = TRUE)

summary(Far_Errors_Right_RSC_HNI)

Far_Errors_Right_RSC_HNI_table <- get_polr_table(Far_Errors_Right_RSC_HNI)
# Significant effects: HNI


# Right RSC HNT
Far_Errors_Right_RSC_HNT <- polr(Far_Errors_Three_Levels ~ Right_RSC_HNT + Age_Months + Mean_FD +
                                   Child_Gender + Parent_Ed_Cont,
                                 data = Listwise_dat,
                                 method = "probit",
                                 Hess = TRUE)

summary(Far_Errors_Right_RSC_HNT)

Far_Errors_Right_RSC_HNT_table <- get_polr_table(Far_Errors_Right_RSC_HNT)
# Significant effects: HNT

# Right RSC RND
Far_Errors_Right_RSC_RND <- polr(Far_Errors_Three_Levels ~ Right_RSC_RND + Age_Months + Mean_FD +
                                   Child_Gender + Parent_Ed_Cont,
                                 data = Listwise_dat,
                                 method = "probit",
                                 Hess = TRUE)

summary(Far_Errors_Right_RSC_RND)

Far_Errors_Right_RSC_RND_table <- get_polr_table(Far_Errors_Right_RSC_RND)
# Significant effects: RND


# Right RSC RNI
Far_Errors_Right_RSC_RNI <- polr(Far_Errors_Three_Levels ~ Right_RSC_RNI + Age_Months + Mean_FD +
                                   Child_Gender + Parent_Ed_Cont,
                                 data = Listwise_dat,
                                 method = "probit",
                                 Hess = TRUE)

summary(Far_Errors_Right_RSC_RNI)

Far_Errors_Right_RSC_RNI_table <- get_polr_table(Far_Errors_Right_RSC_RNI)
# Significant effects: None


# Right RSC RNT
Far_Errors_Right_RSC_RNT <- polr(Far_Errors_Three_Levels ~ Right_RSC_RNT + Age_Months + Mean_FD +
                                   Child_Gender + Parent_Ed_Cont,
                                 data = Listwise_dat,
                                 method = "probit",
                                 Hess = TRUE)

summary(Far_Errors_Right_RSC_RNT)

Far_Errors_Right_RSC_RNT_table <- get_polr_table(Far_Errors_Right_RSC_RNT)
# Significant effects: None

# Running Left PHG Geometric Models ------------------------------------------------
# Left PHG FNT
Far_Errors_Left_PHG_FNT <- polr(Far_Errors_Three_Levels ~ Left_PHG_FNT + Age_Months + Mean_FD +
                                  Child_Gender + Parent_Ed_Cont,
                                data = Listwise_dat,
                                method = "probit",
                                Hess = TRUE)

summary(Far_Errors_Left_PHG_FNT)

Far_Errors_Left_PHG_FNT_table <- get_polr_table(Far_Errors_Left_PHG_FNT)
# Significant effects: None

# Left PHG HND
Far_Errors_Left_PHG_HND <- polr(Far_Errors_Three_Levels ~ Left_PHG_HND + Age_Months + Mean_FD +
                                  Child_Gender + Parent_Ed_Cont,
                                data = Listwise_dat,
                                method = "probit",
                                Hess = TRUE)

summary(Far_Errors_Left_PHG_HND)

Far_Errors_Left_PHG_HND_table <- get_polr_table(Far_Errors_Left_PHG_HND)
# Significant effects: None

# Left PHG HNI
Far_Errors_Left_PHG_HNI <- polr(Far_Errors_Three_Levels ~ Left_PHG_HNI + Age_Months + Mean_FD +
                                  Child_Gender + Parent_Ed_Cont,
                                data = Listwise_dat,
                                method = "probit",
                                Hess = TRUE)

summary(Far_Errors_Left_PHG_HNI)

Far_Errors_Left_PHG_HNI_table <- get_polr_table(Far_Errors_Left_PHG_HNI)
# Significant effects: None


# Left PHG HNT
Far_Errors_Left_PHG_HNT <- polr(Far_Errors_Three_Levels ~ Left_PHG_HNT + Age_Months + Mean_FD +
                                  Child_Gender + Parent_Ed_Cont,
                                data = Listwise_dat,
                                method = "probit",
                                Hess = TRUE)

summary(Far_Errors_Left_PHG_HNT)

Far_Errors_Left_PHG_HNT_table <- get_polr_table(Far_Errors_Left_PHG_HNT)
# Significant effects: None

# Left PHG RND
Far_Errors_Left_PHG_RND <- polr(Far_Errors_Three_Levels ~ Left_PHG_RND + Age_Months + Mean_FD +
                                  Child_Gender + Parent_Ed_Cont,
                                data = Listwise_dat,
                                method = "probit",
                                Hess = TRUE)

summary(Far_Errors_Left_PHG_RND)

Far_Errors_Left_PHG_RND_table <- get_polr_table(Far_Errors_Left_PHG_RND)
# Significant effects: RND


# Left PHG RNI
Far_Errors_Left_PHG_RNI <- polr(Far_Errors_Three_Levels ~ Left_PHG_RNI + Age_Months + Mean_FD +
                                  Child_Gender + Parent_Ed_Cont,
                                data = Listwise_dat,
                                method = "probit",
                                Hess = TRUE)

summary(Far_Errors_Left_PHG_RNI)

Far_Errors_Left_PHG_RNI_table <- get_polr_table(Far_Errors_Left_PHG_RNI)
# Significant effects: None


# Left PHG RNT
Far_Errors_Left_PHG_RNT <- polr(Far_Errors_Three_Levels ~ Left_PHG_RNT + Age_Months + Mean_FD +
                                  Child_Gender + Parent_Ed_Cont,
                                data = Listwise_dat,
                                method = "probit",
                                Hess = TRUE)

summary(Far_Errors_Left_PHG_RNT)

Far_Errors_Left_PHG_RNT_table <- get_polr_table(Far_Errors_Left_PHG_RNT)
# Significant effects: None

# Running Right PHG Geometric Models ------------------------------------------------
# Right PHG FNT
Far_Errors_Right_PHG_FNT <- polr(Far_Errors_Three_Levels ~ Right_PHG_FNT + Age_Months + Mean_FD +
                                   Child_Gender + Parent_Ed_Cont,
                                 data = Listwise_dat,
                                 method = "probit",
                                 Hess = TRUE)

summary(Far_Errors_Right_PHG_FNT)

Far_Errors_Right_PHG_FNT_table <- get_polr_table(Far_Errors_Right_PHG_FNT)
# Significant effects: None

# Right PHG HND
Far_Errors_Right_PHG_HND <- polr(Far_Errors_Three_Levels ~ Right_PHG_HND + Age_Months + Mean_FD +
                                   Child_Gender + Parent_Ed_Cont,
                                 data = Listwise_dat,
                                 method = "probit",
                                 Hess = TRUE)

summary(Far_Errors_Right_PHG_HND)

Far_Errors_Right_PHG_HND_table <- get_polr_table(Far_Errors_Right_PHG_HND)
# Significant effects: None

# Right PHG HNI
Far_Errors_Right_PHG_HNI <- polr(Far_Errors_Three_Levels ~ Right_PHG_HNI + Age_Months + Mean_FD +
                                   Child_Gender + Parent_Ed_Cont,
                                 data = Listwise_dat,
                                 method = "probit",
                                 Hess = TRUE)

summary(Far_Errors_Right_PHG_HNI)

Far_Errors_Right_PHG_HNI_table <- get_polr_table(Far_Errors_Right_PHG_HNI)
# Significant effects: HNI


# Right PHG HNT
Far_Errors_Right_PHG_HNT <- polr(Far_Errors_Three_Levels ~ Right_PHG_HNT + Age_Months + Mean_FD +
                                   Child_Gender + Parent_Ed_Cont,
                                 data = Listwise_dat,
                                 method = "probit",
                                 Hess = TRUE)

summary(Far_Errors_Right_PHG_HNT)

Far_Errors_Right_PHG_HNT_table <- get_polr_table(Far_Errors_Right_PHG_HNT)
# Significant effects: None

# Right PHG RND
Far_Errors_Right_PHG_RND <- polr(Far_Errors_Three_Levels ~ Right_PHG_RND + Age_Months + Mean_FD +
                                   Child_Gender + Parent_Ed_Cont,
                                 data = Listwise_dat,
                                 method = "probit",
                                 Hess = TRUE)

summary(Far_Errors_Right_PHG_RND)

Far_Errors_Right_PHG_RND_table <- get_polr_table(Far_Errors_Right_PHG_RND)
# Significant effects: None


# Right PHG RNI
Far_Errors_Right_PHG_RNI <- polr(Far_Errors_Three_Levels ~ Right_PHG_RNI + Age_Months + Mean_FD +
                                   Child_Gender + Parent_Ed_Cont,
                                 data = Listwise_dat,
                                 method = "probit",
                                 Hess = TRUE)

summary(Far_Errors_Right_PHG_RNI)

Far_Errors_Right_PHG_RNI_table <- get_polr_table(Far_Errors_Right_PHG_RNI)
# Significant effects: RNI


# Right PHG RNT
Far_Errors_Right_PHG_RNT <- polr(Far_Errors_Three_Levels ~ Right_PHG_RNT + Age_Months + Mean_FD +
                                   Child_Gender + Parent_Ed_Cont,
                                 data = Listwise_dat,
                                 method = "probit",
                                 Hess = TRUE)

summary(Far_Errors_Right_PHG_RNT)

Far_Errors_Right_PHG_RNT_table <- get_polr_table(Far_Errors_Right_PHG_RNT)
# Significant effects: RNT




# Function for Writing Tables ---------------------------------------------
write_polr_table_csv <- function(model,
                                 file,
                                 digits_coef = 2,
                                 digits_p = 3,
                                 conf_level = 0.95) {
  
  # -----------------------------
  # Validate model object
  # -----------------------------
  if (!inherits(model, "polr")) {
    stop("Input 'model' must be a MASS::polr object.")
  }
  
  # -----------------------------
  # Extract coefficient summary
  # -----------------------------
  S <- coef(summary(model))
  
  est <- S[, "Value"]
  se  <- S[, "Std. Error"]
  tval <- S[, "t value"]
  
  # Two-tailed p-values
  p <- 2 * pnorm(abs(tval), lower.tail = FALSE)
  
  # -----------------------------
  # Wald confidence intervals
  # -----------------------------
  z <- qnorm(1 - (1 - conf_level) / 2)
  
  ci_lower <- est - z * se
  ci_upper <- est + z * se
  
  # CI label based on confidence level
  ci_label <- paste0(round(conf_level * 100), "% CI")
  
  # -----------------------------
  # Build coefficient table
  # -----------------------------
  coef_tbl <- data.frame(
    Term = rownames(S),
    Value = round(est, digits_coef),
    `Std. Error` = round(se, digits_coef),
    `t value` = round(tval, digits_coef),
    `p value` = round(p, digits_p),
    CI = paste0(
      "[",
      round(ci_lower, digits_coef),
      ", ",
      round(ci_upper, digits_coef),
      "]"
    ),
    row.names = NULL,
    stringsAsFactors = FALSE
  )
  
  names(coef_tbl)[6] <- ci_label
  
  # -----------------------------
  # Model fit statistics
  # -----------------------------
  ll <- as.numeric(logLik(model))
  aic <- AIC(model)
  bic <- BIC(model)
  
  # Null model for McFadden R2
  null_model <- update(model, . ~ 1)
  ll_null <- as.numeric(logLik(null_model))
  
  pseudo_r2 <- 1 - (ll / ll_null)
  
  fit_tbl <- data.frame(
    Term = c("Log Likelihood", "AIC", "BIC", "McFadden R2"),
    Value = round(c(ll, aic, bic, pseudo_r2), digits_coef),
    `Std. Error` = NA,
    `t value` = NA,
    `p value` = NA,
    stringsAsFactors = FALSE
  )
  
  fit_tbl[[ci_label]] <- NA
  
  # -----------------------------
  # Combine results
  # -----------------------------
  final_tbl <- rbind(coef_tbl, fit_tbl)
  
  # -----------------------------
  # Write CSV
  # -----------------------------
  write.csv(final_tbl, file = file, row.names = FALSE)
  
  return(final_tbl)
}





# Writing Tables ----------------------------------------------------------
write_polr_table_csv(
  Geo_LA_HNT,
  "Path/To/Geo_LA_HNT_Listwise.csv"
)

write_polr_table_csv(
  Geo_RA_HNT,
  "Path/To/Geo_RA_HNT_Listwise.csv"
)

write_polr_table_csv(
  Geo_LP_HNT,
  "Path/To/Geo_LP_HNT_Listwise.csv"
)

write_polr_table_csv(
  Geo_RP_HNT,
  "Path/To/Geo_RP_HNT_Listwise.csv"
)

write_polr_table_csv(
  Geo_Left_RSC_HNT,
  "Path/To/Geo_Left_RSC_HNT_Listwise.csv"
)

write_polr_table_csv(
  Geo_Right_RSC_HNT,
  "Path/To/Geo_Right_RSC_HNT_Listwise.csv"
)

write_polr_table_csv(
  Geo_Left_PHG_HNT,
  "Path/To/Geo_Left_PHG_HNT_Listwise.csv"
)

write_polr_table_csv(
  Geo_Right_PHG_HNT,
  "Path/To/Geo_Right_PHG_HNT_Listwise.csv"
)

write_polr_table_csv(
  Geo_LA_RND,
  "Path/To/Geo_LA_RND_Listwise.csv"
)

write_polr_table_csv(
  Geo_RA_RND,
  "Path/To/Geo_RA_RND_Listwise.csv"
)

write_polr_table_csv(
  Geo_LP_RND,
  "Path/To/Geo_LP_RND_Listwise.csv"
)

write_polr_table_csv(
  Geo_RP_RND,
  "Path/To/Geo_RP_RND_Listwise.csv"
)

write_polr_table_csv(
  Geo_Left_RSC_RND,
  "Path/To/Geo_Left_RSC_RND_Listwise.csv"
)

write_polr_table_csv(
  Geo_Right_RSC_RND,
  "Path/To/Geo_Right_RSC_RND_Listwise.csv"
)

write_polr_table_csv(
  Geo_Left_PHG_RND,
  "Path/To/Geo_Left_PHG_RND_Listwise.csv"
)

write_polr_table_csv(
  Geo_Right_PHG_RND,
  "Path/To/Geo_Right_PHG_RND_Listwise.csv"
)

write_polr_table_csv(
  Geo_LA_RNI,
  "Path/To/Geo_LA_RNI_Listwise.csv"
)

write_polr_table_csv(
  Geo_RA_RNI,
  "Path/To/Geo_RA_RNI_Listwise.csv"
)

write_polr_table_csv(
  Geo_LP_RNI,
  "Path/To/Geo_LP_RNI_Listwise.csv"
)

write_polr_table_csv(
  Geo_RP_RNI,
  "Path/To/Geo_RP_RNI_Listwise.csv"
)

write_polr_table_csv(
  Geo_Left_RSC_RNI,
  "Path/To/Geo_Left_RSC_RNI_Listwise.csv"
)

write_polr_table_csv(
  Geo_Right_RSC_RNI,
  "Path/To/Geo_Right_RSC_RNI_Listwise.csv"
)

write_polr_table_csv(
  Geo_Left_PHG_RNI,
  "Path/To/Geo_Left_PHG_RNI_Listwise.csv"
)

write_polr_table_csv(
  Geo_Right_PHG_RNI,
  "Path/To/Geo_Right_PHG_RNI_Listwise.csv"
)


write_polr_table_csv(
  Geo_LA_RNT,
  "Path/To/Geo_LA_RNT_Listwise.csv"
)

write_polr_table_csv(
  Geo_RA_RNT,
  "Path/To/Geo_RA_RNT_Listwise.csv"
)

write_polr_table_csv(
  Geo_LP_RNT,
  "Path/To/Geo_LP_RNT_Listwise.csv"
)

write_polr_table_csv(
  Geo_RP_RNT,
  "Path/To/Geo_RP_RNT_Listwise.csv"
)

write_polr_table_csv(
  Geo_Left_RSC_RNT,
  "Path/To/Geo_Left_RSC_RNT_Listwise.csv"
)

write_polr_table_csv(
  Geo_Right_RSC_RNT,
  "Path/To/Geo_Right_RSC_RNT_Listwise.csv"
)

write_polr_table_csv(
  Geo_Left_PHG_RNT,
  "Path/To/Geo_Left_PHG_RNT_Listwise.csv"
)

write_polr_table_csv(
  Geo_Right_PHG_RNT,
  "Path/To/Geo_Right_PHG_RNT_Listwise.csv"
)

write_polr_table_csv(
  Landmark_LA_HNT,
  "Path/To/Landmark_LA_HNT_Listwise.csv"
)

write_polr_table_csv(
  Landmark_RA_HNT,
  "Path/To/Landmark_RA_HNT_Listwise.csv"
)

write_polr_table_csv(
  Landmark_LP_HNT,
  "Path/To/Landmark_LP_HNT_Listwise.csv"
)

write_polr_table_csv(
  Landmark_RP_HNT,
  "Path/To/Landmark_RP_HNT_Listwise.csv"
)

write_polr_table_csv(
  Landmark_Left_RSC_HNT,
  "Path/To/Landmark_Left_RSC_HNT_Listwise.csv"
)

write_polr_table_csv(
  Landmark_Right_RSC_HNT,
  "Path/To/Landmark_Right_RSC_HNT_Listwise.csv"
)

write_polr_table_csv(
  Landmark_Left_PHG_HNT,
  "Path/To/Landmark_Left_PHG_HNT_Listwise.csv"
)

write_polr_table_csv(
  Landmark_Right_PHG_HNT,
  "Path/To/Landmark_Right_PHG_HNT_Listwise.csv"
)

write_polr_table_csv(
  Landmark_LA_RND,
  "Path/To/Landmark_LA_RND_Listwise.csv"
)

write_polr_table_csv(
  Landmark_RA_RND,
  "Path/To/Landmark_RA_RND_Listwise.csv"
)

write_polr_table_csv(
  Landmark_LP_RND,
  "Path/To/Landmark_LP_RND_Listwise.csv"
)

write_polr_table_csv(
  Landmark_RP_RND,
  "Path/To/Landmark_RP_RND_Listwise.csv"
)

write_polr_table_csv(
  Landmark_Left_RSC_RND,
  "Path/To/Landmark_Left_RSC_RND_Listwise.csv"
)

write_polr_table_csv(
  Landmark_Right_RSC_RND,
  "Path/To/Landmark_Right_RSC_RND_Listwise.csv"
)

write_polr_table_csv(
  Landmark_Left_PHG_RND,
  "Path/To/Landmark_Left_PHG_RND_Listwise.csv"
)

write_polr_table_csv(
  Landmark_Right_PHG_RND,
  "Path/To/Landmark_Right_PHG_RND_Listwise.csv"
)

write_polr_table_csv(
  Landmark_LA_RNI,
  "Path/To/Landmark_LA_RNI_Listwise.csv"
)

write_polr_table_csv(
  Landmark_RA_RNI,
  "Path/To/Landmark_RA_RNI_Listwise.csv"
)

write_polr_table_csv(
  Landmark_LP_RNI,
  "Path/To/Landmark_LP_RNI_Listwise.csv"
)

write_polr_table_csv(
  Landmark_RP_RNI,
  "Path/To/Landmark_RP_RNI_Listwise.csv"
)

write_polr_table_csv(
  Landmark_Left_RSC_RNI,
  "Path/To/Landmark_Left_RSC_RNI_Listwise.csv"
)

write_polr_table_csv(
  Landmark_Right_RSC_RNI,
  "Path/To/Landmark_Right_RSC_RNI_Listwise.csv"
)

write_polr_table_csv(
  Landmark_Left_PHG_RNI,
  "Path/To/Landmark_Left_PHG_RNI_Listwise.csv"
)

write_polr_table_csv(
  Landmark_Right_PHG_RNI,
  "Path/To/Landmark_Right_PHG_RNI_Listwise.csv"
)


write_polr_table_csv(
  Landmark_LA_RNT,
  "Path/To/Landmark_LA_RNT_Listwise.csv"
)

write_polr_table_csv(
  Landmark_RA_RNT,
  "Path/To/Landmark_RA_RNT_Listwise.csv"
)

write_polr_table_csv(
  Landmark_LP_RNT,
  "Path/To/Landmark_LP_RNT_Listwise.csv"
)

write_polr_table_csv(
  Landmark_RP_RNT,
  "Path/To/Landmark_RP_RNT_Listwise.csv"
)

write_polr_table_csv(
  Landmark_Left_RSC_RNT,
  "Path/To/Landmark_Left_RSC_RNT_Listwise.csv"
)

write_polr_table_csv(
  Landmark_Right_RSC_RNT,
  "Path/To/Landmark_Right_RSC_RNT_Listwise.csv"
)

write_polr_table_csv(
  Landmark_Left_PHG_RNT,
  "Path/To/Landmark_Left_PHG_RNT_Listwise.csv"
)

write_polr_table_csv(
  Landmark_Right_PHG_RNT,
  "Path/To/Landmark_Right_PHG_RNT_Listwise.csv"
)


# Multiple Comparisons ----------------------------------------------------
# ---------------------------
# Collect Geo HNT results objects
# ---------------------------
Geo_HNT_models <- list(
  LA  = Geo_LA_HNT_table,
  RA  = Geo_RA_HNT_table,
  LP  = Geo_LP_HNT_table,
  RP  = Geo_RP_HNT_table,
  L_RSC = Geo_Left_RSC_HNT_table,
  R_RSC = Geo_Right_RSC_HNT_table,
  L_PHG = Geo_Left_PHG_HNT_table,
  R_PHG = Geo_Right_PHG_HNT_table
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
HNT_Geo_pvals <- sapply(names(Geo_HNT_models), function(nm) {
  tab  <- Geo_HNT_models[[nm]]
  pred <- Geo_HNT_predictors[[nm]]
  
  # Ensure rownames exist
  if (is.null(rownames(tab))) {
    stop(paste("No rownames in table:", nm))
  }
  
  # Find p-value column flexibly
  p_col <- grep("^p", colnames(tab), ignore.case = TRUE, value = TRUE)[1]
  if (is.na(p_col)) {
    stop(paste("No p-value column found in:", nm))
  }
  
  # Extract safely
  if (pred %in% rownames(tab)) {
    as.numeric(tab[pred, p_col])
  } else {
    NA_real_
  }
})

# Drop NAs before correction (important)
valid_idx <- !is.na(HNT_Geo_pvals)

HNT_Geo_pvals_FDR  <- rep(NA_real_, length(HNT_Geo_pvals))
HNT_Geo_pvals_Bonf <- rep(NA_real_, length(HNT_Geo_pvals))

HNT_Geo_pvals_FDR[valid_idx]  <- p.adjust(HNT_Geo_pvals[valid_idx], method = "fdr")
HNT_Geo_pvals_Bonf[valid_idx] <- p.adjust(HNT_Geo_pvals[valid_idx], method = "bonferroni")

# ---------------------------
# Collect Geo RND results objects
# ---------------------------
Geo_RND_models <- list(
  LA  = Geo_LA_RND_table,
  RA  = Geo_RA_RND_table,
  LP  = Geo_LP_RND_table,
  RP  = Geo_RP_RND_table,
  L_RSC = Geo_Left_RSC_RND_table,
  R_RSC = Geo_Right_RSC_RND_table,
  L_PHG = Geo_Left_PHG_RND_table,
  R_PHG = Geo_Right_PHG_RND_table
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
RND_Geo_pvals <- sapply(names(Geo_RND_models), function(nm) {
  tab  <- Geo_RND_models[[nm]]
  pred <- Geo_RND_predictors[[nm]]
  
  # Ensure rownames exist
  if (is.null(rownames(tab))) {
    stop(paste("No rownames in table:", nm))
  }
  
  # Find p-value column flexibly
  p_col <- grep("^p", colnames(tab), ignore.case = TRUE, value = TRUE)[1]
  if (is.na(p_col)) {
    stop(paste("No p-value column found in:", nm))
  }
  
  # Extract safely
  if (pred %in% rownames(tab)) {
    as.numeric(tab[pred, p_col])
  } else {
    NA_real_
  }
})

# Drop NAs before correction (important)
valid_idx <- !is.na(RND_Geo_pvals)

RND_Geo_pvals_FDR  <- rep(NA_real_, length(RND_Geo_pvals))
RND_Geo_pvals_Bonf <- rep(NA_real_, length(RND_Geo_pvals))

RND_Geo_pvals_FDR[valid_idx]  <- p.adjust(RND_Geo_pvals[valid_idx], method = "fdr")
RND_Geo_pvals_Bonf[valid_idx] <- p.adjust(RND_Geo_pvals[valid_idx], method = "bonferroni")

# ---------------------------
# Collect Geo RNI results objects
# ---------------------------
Geo_RNI_models <- list(
  LA  = Geo_LA_RNI_table,
  RA  = Geo_RA_RNI_table,
  LP  = Geo_LP_RNI_table,
  RP  = Geo_RP_RNI_table,
  L_RSC = Geo_Left_RSC_RNI_table,
  R_RSC = Geo_Right_RSC_RNI_table,
  L_PHG = Geo_Left_PHG_RNI_table,
  R_PHG = Geo_Right_PHG_RNI_table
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
RNI_Geo_pvals <- sapply(names(Geo_RNI_models), function(nm) {
  tab  <- Geo_RNI_models[[nm]]
  pred <- Geo_RNI_predictors[[nm]]
  
  # Ensure rownames exist
  if (is.null(rownames(tab))) {
    stop(paste("No rownames in table:", nm))
  }
  
  # Find p-value column flexibly
  p_col <- grep("^p", colnames(tab), ignore.case = TRUE, value = TRUE)[1]
  if (is.na(p_col)) {
    stop(paste("No p-value column found in:", nm))
  }
  
  # Extract safely
  if (pred %in% rownames(tab)) {
    as.numeric(tab[pred, p_col])
  } else {
    NA_real_
  }
})

# Drop NAs before correction (important)
valid_idx <- !is.na(RNI_Geo_pvals)

RNI_Geo_pvals_FDR  <- rep(NA_real_, length(RNI_Geo_pvals))
RNI_Geo_pvals_Bonf <- rep(NA_real_, length(RNI_Geo_pvals))

RNI_Geo_pvals_FDR[valid_idx]  <- p.adjust(RNI_Geo_pvals[valid_idx], method = "fdr")
RNI_Geo_pvals_Bonf[valid_idx] <- p.adjust(RNI_Geo_pvals[valid_idx], method = "bonferroni")

# ---------------------------
# Collect Geo RNT results objects
# ---------------------------
Geo_RNT_models <- list(
  LA  = Geo_LA_RNT_table,
  RA  = Geo_RA_RNT_table,
  LP  = Geo_LP_RNT_table,
  RP  = Geo_RP_RNT_table,
  L_RSC = Geo_Left_RSC_RNT_table,
  R_RSC = Geo_Right_RSC_RNT_table,
  L_PHG = Geo_Left_PHG_RNT_table,
  R_PHG = Geo_Right_PHG_RNT_table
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
RNT_Geo_pvals <- sapply(names(Geo_RNT_models), function(nm) {
  tab  <- Geo_RNT_models[[nm]]
  pred <- Geo_RNT_predictors[[nm]]
  
  # Ensure rownames exist
  if (is.null(rownames(tab))) {
    stop(paste("No rownames in table:", nm))
  }
  
  # Find p-value column flexibly
  p_col <- grep("^p", colnames(tab), ignore.case = TRUE, value = TRUE)[1]
  if (is.na(p_col)) {
    stop(paste("No p-value column found in:", nm))
  }
  
  # Extract safely
  if (pred %in% rownames(tab)) {
    as.numeric(tab[pred, p_col])
  } else {
    NA_real_
  }
})

# Drop NAs before correction (important)
valid_idx <- !is.na(RNT_Geo_pvals)

RNT_Geo_pvals_FDR  <- rep(NA_real_, length(RNT_Geo_pvals))
RNT_Geo_pvals_Bonf <- rep(NA_real_, length(RNT_Geo_pvals))

RNT_Geo_pvals_FDR[valid_idx]  <- p.adjust(RNT_Geo_pvals[valid_idx], method = "fdr")
RNT_Geo_pvals_Bonf[valid_idx] <- p.adjust(RNT_Geo_pvals[valid_idx], method = "bonferroni")

# ---------------------------
# Collect Landmark HNT results objects
# ---------------------------
Landmark_HNT_models <- list(
  LA  = Landmark_LA_HNT_table,
  RA  = Landmark_RA_HNT_table,
  LP  = Landmark_LP_HNT_table,
  RP  = Landmark_RP_HNT_table,
  L_RSC = Landmark_Left_RSC_HNT_table,
  R_RSC = Landmark_Right_RSC_HNT_table,
  L_PHG = Landmark_Left_PHG_HNT_table,
  R_PHG = Landmark_Right_PHG_HNT_table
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
HNT_Landmark_pvals <- sapply(names(Landmark_HNT_models), function(nm) {
  tab  <- Landmark_HNT_models[[nm]]
  pred <- Landmark_HNT_predictors[[nm]]
  
  # Ensure rownames exist
  if (is.null(rownames(tab))) {
    stop(paste("No rownames in table:", nm))
  }
  
  # Find p-value column flexibly
  p_col <- grep("^p", colnames(tab), ignore.case = TRUE, value = TRUE)[1]
  if (is.na(p_col)) {
    stop(paste("No p-value column found in:", nm))
  }
  
  # Extract safely
  if (pred %in% rownames(tab)) {
    as.numeric(tab[pred, p_col])
  } else {
    NA_real_
  }
})

# Drop NAs before correction (important)
valid_idx <- !is.na(HNT_Landmark_pvals)

HNT_Landmark_pvals_FDR  <- rep(NA_real_, length(HNT_Landmark_pvals))
HNT_Landmark_pvals_Bonf <- rep(NA_real_, length(HNT_Landmark_pvals))

HNT_Landmark_pvals_FDR[valid_idx]  <- p.adjust(HNT_Landmark_pvals[valid_idx], method = "fdr")
HNT_Landmark_pvals_Bonf[valid_idx] <- p.adjust(HNT_Landmark_pvals[valid_idx], method = "bonferroni")

# ---------------------------
# Collect Landmark RND results objects
# ---------------------------
Landmark_RND_models <- list(
  LA  = Landmark_LA_RND_table,
  RA  = Landmark_RA_RND_table,
  LP  = Landmark_LP_RND_table,
  RP  = Landmark_RP_RND_table,
  L_RSC = Landmark_Left_RSC_RND_table,
  R_RSC = Landmark_Right_RSC_RND_table,
  L_PHG = Landmark_Left_PHG_RND_table,
  R_PHG = Landmark_Right_PHG_RND_table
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
RND_Landmark_pvals <- sapply(names(Landmark_RND_models), function(nm) {
  tab  <- Landmark_RND_models[[nm]]
  pred <- Landmark_RND_predictors[[nm]]
  
  # Ensure rownames exist
  if (is.null(rownames(tab))) {
    stop(paste("No rownames in table:", nm))
  }
  
  # Find p-value column flexibly
  p_col <- grep("^p", colnames(tab), ignore.case = TRUE, value = TRUE)[1]
  if (is.na(p_col)) {
    stop(paste("No p-value column found in:", nm))
  }
  
  # Extract safely
  if (pred %in% rownames(tab)) {
    as.numeric(tab[pred, p_col])
  } else {
    NA_real_
  }
})

# Drop NAs before correction (important)
valid_idx <- !is.na(RND_Landmark_pvals)

RND_Landmark_pvals_FDR  <- rep(NA_real_, length(RND_Landmark_pvals))
RND_Landmark_pvals_Bonf <- rep(NA_real_, length(RND_Landmark_pvals))

RND_Landmark_pvals_FDR[valid_idx]  <- p.adjust(RND_Landmark_pvals[valid_idx], method = "fdr")
RND_Landmark_pvals_Bonf[valid_idx] <- p.adjust(RND_Landmark_pvals[valid_idx], method = "bonferroni")

# ---------------------------
# Collect Landmark RNI results objects
# ---------------------------
Landmark_RNI_models <- list(
  LA  = Landmark_LA_RNI_table,
  RA  = Landmark_RA_RNI_table,
  LP  = Landmark_LP_RNI_table,
  RP  = Landmark_RP_RNI_table,
  L_RSC = Landmark_Left_RSC_RNI_table,
  R_RSC = Landmark_Right_RSC_RNI_table,
  L_PHG = Landmark_Left_PHG_RNI_table,
  R_PHG = Landmark_Right_PHG_RNI_table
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
RNI_Landmark_pvals <- sapply(names(Landmark_RNI_models), function(nm) {
  tab  <- Landmark_RNI_models[[nm]]
  pred <- Landmark_RNI_predictors[[nm]]
  
  # Ensure rownames exist
  if (is.null(rownames(tab))) {
    stop(paste("No rownames in table:", nm))
  }
  
  # Find p-value column flexibly
  p_col <- grep("^p", colnames(tab), ignore.case = TRUE, value = TRUE)[1]
  if (is.na(p_col)) {
    stop(paste("No p-value column found in:", nm))
  }
  
  # Extract safely
  if (pred %in% rownames(tab)) {
    as.numeric(tab[pred, p_col])
  } else {
    NA_real_
  }
})

# Drop NAs before correction (important)
valid_idx <- !is.na(RNI_Landmark_pvals)

RNI_Landmark_pvals_FDR  <- rep(NA_real_, length(RNI_Landmark_pvals))
RNI_Landmark_pvals_Bonf <- rep(NA_real_, length(RNI_Landmark_pvals))

RNI_Landmark_pvals_FDR[valid_idx]  <- p.adjust(RNI_Landmark_pvals[valid_idx], method = "fdr")
RNI_Landmark_pvals_Bonf[valid_idx] <- p.adjust(RNI_Landmark_pvals[valid_idx], method = "bonferroni")

# ---------------------------
# Collect Landmark RNT results objects
# ---------------------------
Landmark_RNT_models <- list(
  LA  = Landmark_LA_RNT_table,
  RA  = Landmark_RA_RNT_table,
  LP  = Landmark_LP_RNT_table,
  RP  = Landmark_RP_RNT_table,
  L_RSC = Landmark_Left_RSC_RNT_table,
  R_RSC = Landmark_Right_RSC_RNT_table,
  L_PHG = Landmark_Left_PHG_RNT_table,
  R_PHG = Landmark_Right_PHG_RNT_table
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
RNT_Landmark_pvals <- sapply(names(Landmark_RNT_models), function(nm) {
  tab  <- Landmark_RNT_models[[nm]]
  pred <- Landmark_RNT_predictors[[nm]]
  
  # Ensure rownames exist
  if (is.null(rownames(tab))) {
    stop(paste("No rownames in table:", nm))
  }
  
  # Find p-value column flexibly
  p_col <- grep("^p", colnames(tab), ignore.case = TRUE, value = TRUE)[1]
  if (is.na(p_col)) {
    stop(paste("No p-value column found in:", nm))
  }
  
  # Extract safely
  if (pred %in% rownames(tab)) {
    as.numeric(tab[pred, p_col])
  } else {
    NA_real_
  }
})

# Drop NAs before correction (important)
valid_idx <- !is.na(RNT_Landmark_pvals)

RNT_Landmark_pvals_FDR  <- rep(NA_real_, length(RNT_Landmark_pvals))
RNT_Landmark_pvals_Bonf <- rep(NA_real_, length(RNT_Landmark_pvals))

RNT_Landmark_pvals_FDR[valid_idx]  <- p.adjust(RNT_Landmark_pvals[valid_idx], method = "fdr")
RNT_Landmark_pvals_Bonf[valid_idx] <- p.adjust(RNT_Landmark_pvals[valid_idx], method = "bonferroni")


