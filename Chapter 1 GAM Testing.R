Wide_dat <- read.csv("/path/to/Wide_Dataset.csv")

Wide_dat <- subset(Wide_dat, Age_Months < 85.0)

New_dat <- subset(Wide_dat, Reorientation_Total_Trials == 8 &
                        !is.na(Whole_Brain_Vol) & !is.na(LA_Vol))

New_n <- nrow(New_dat) # had to take out kid with 7 trials, some of the models didn't like the NA value
# 85

# Renaming variables from FreeSurfer output
# Change lh_aparc_a2009s_stats_g_cingul_post_ventral_volume to Left_RSC_Vol
names(New_dat)[names(New_dat) == "lh_aparc_a2009s_stats_g_cingul_post_ventral_volume"] <- "Left_RSC_Vol"

# Change rh_aparc_a2009s_stats_g_cingul_post_ventral_volume to Right_RSC_Vol
names(New_dat)[names(New_dat) == "rh_aparc_a2009s_stats_g_cingul_post_ventral_volume"] <- "Right_RSC_Vol"

# Change lh_aparc_a2009s_stats_g_oc_temp_med_parahip_volume to Left_PHG_Vol
names(New_dat)[names(New_dat) == "lh_aparc_a2009s_stats_g_oc_temp_med_parahip_volume"] <- "Left_PHG_Vol"

# Change rh_aparc_a2009s_stats_g_oc_temp_med_parahip_volume to Right_PHG_Vol
names(New_dat)[names(New_dat) == "rh_aparc_a2009s_stats_g_oc_temp_med_parahip_volume"] <- "Right_PHG_Vol"

# Change Landmark_Strategy to Landmark_Strategy
names(New_dat)[names(New_dat) == "Landmark_Strategy"] <- "Landmark_Strategy"

# Change First_4_Feat to First_4_Landmark
names(New_dat)[names(New_dat) == "First_4_Feat"] <- "First_4_Landmark"

# Change Last_4_Feat to Last_4_Landmark
names(New_dat)[names(New_dat) == "Last_4_Feat"] <- "Last_4_Landmark"

# Scaling volume variables
New_dat$Whole_Brain_Vol_scaled <- scale(New_dat$Whole_Brain_Vol)
New_dat$LA_Vol_scaled <- scale(New_dat$LA_Vol)
New_dat$RA_Vol_scaled <- scale(New_dat$RA_Vol)
New_dat$LP_Vol_scaled <- scale(New_dat$LP_Vol)
New_dat$RP_Vol_scaled <- scale(New_dat$RP_Vol)
New_dat$Ant_Vol_scaled <- scale(New_dat$Ant_Vol)
New_dat$Post_Vol_scaled <- scale(New_dat$Post_Vol)
New_dat$Left_RSC_Vol_scaled <- scale(New_dat$Left_RSC_Vol)
New_dat$Right_RSC_Vol_scaled <- scale(New_dat$Right_RSC_Vol)
New_dat$Left_PHG_Vol_scaled <- scale(New_dat$Left_PHG_Vol)
New_dat$Right_PHG_Vol_scaled <- scale(New_dat$Right_PHG_Vol)

# Correct_Corner_T = combined strategy 
# Geo_T = geometric strategy 
# Feat_T = landmark strategy
# Diagonal_Corner_T = diagonal corner error
# Near_Corner_T = near corner error
# Far_Corner_T = far corner error

# Make into Long Data, Original Version -----------------------------------
# Including this so you can see what I meant by it's a poor fit

Original_Long <- New_dat %>%
  select(Subject,
         starts_with("Correct_Corner_T"),
         starts_with("Diagonal_Corner_T"),
         starts_with("Near_Corner_T"),
         starts_with("Far_Corner_T"),
         starts_with("Geo_T"),
         starts_with("Feat_T")) %>%
  pivot_longer(
    cols = -Subject,
    names_to = "Response_Trial",
    values_to = "Response"
  ) %>%
  separate(Response_Trial, into = c("Response_Type", "Trial"), sep = "_T") %>%
  mutate(Trial = as.numeric(Trial)) %>%
  arrange(Subject, Response_Type, Trial)

response_types <- c("Correct_Corner", "Diagonal_Corner", "Near_Corner",
                    "Far_Corner", "Geo", "Feat")

Original_gam_models <- list()
Original_fitted_data <- list()
Original_plots <- list()

# Loop to fit and store each GAM
for (resp_type in response_types) {
  
  # Filter to relevant rows
  data_i <- Original_Long %>% filter(Response_Type == resp_type)
  
  # Fit GAM
  gam_i <- gam(Response ~ s(Trial, bs = "cs", k = 5),
               data = data_i,
               family = binomial)
  
  # Store model
  gam_models[[resp_type]] <- gam_i
  
  # Add fitted values and store data
  fitted_data[[resp_type]] <- data_i %>%
    mutate(Fitted = predict(gam_i, type = "response"))
  
  # Create and store plot
  plots[[resp_type]] <- ggplot(fitted_data[[resp_type]], aes(x = Trial, y = Fitted)) +
    geom_line(size = 1.5, color = "steelblue") +
    labs(
      title = paste("Nonlinear Learning Trajectory –", resp_type),
      x = "Trial",
      y = "Predicted Probability of Use"
    ) +
    theme_minimal()
}

summary(gam_models[["Correct_Corner"]])
# No effect of trial, Deviance explained = 0.167%

summary(gam_models[["Geo"]])  
#No effect of trial, Deviance explained = 0.084%

summary(gam_models[["Feat"]]) 
# Significant effect of trial, Deviance explained = 0.745%

summary(gam_models[["Diagonal_Corner"]])  
# Significant effect of trial, Deviance explained = 1.01%

summary(gam_models[["Near_Corner"]])  
# No effect of trial, Deviance explained = 0.66%

summary(gam_models[["Far_Corner"]])  
# No effect of trial, Deviance explained = < .001%

print(plots[["Correct_Corner"]]) 
print(plots[["Geo"]]) 
print(plots[["Feat"]]) 
print(plots[["Diagonal_Corner"]]) 
print(plots[["Near_Corner"]]) 
print(plots[["Far_Corner"]]) 


# Make into Long Data, Cumulative Version -----------------------------------------------------
"Original version treated responses as binary (0 = did not use that strategy,
1 = made response associated with that strategy or error). This version adds responses 
across each trail, so Correct_Corner_T6 would be the number of correct corner responses through trial 6, 
Geo_T5 would be the number of trials with a diagonal error and correct corner 
response through trial 5."

Trial_Long <- New_dat %>%
  select(Subject,
         starts_with("Correct_Corner_T"),
         starts_with("Diagonal_Corner_T"),
         starts_with("Near_Corner_T"),
         starts_with("Far_Corner_T"),
         starts_with("Geo_T"),
         starts_with("Feat_T")) %>%
  pivot_longer(
    cols = -Subject,
    names_to = "Response_Trial",
    values_to = "Response"
  ) %>%
  separate(Response_Trial, into = c("Response_Type", "Trial"), sep = "_T") %>%
  mutate(Trial = as.integer(Trial)) %>%
  arrange(Subject, Response_Type, Trial)

# Cumulative Responses 
Trial_Long <- Trial_Long %>%
  group_by(Subject, Response_Type) %>%
  mutate(Cumulative_Response = cumsum(Response)) %>%
  ungroup()

# Join with original now so every row keeps subject-level info
Long_dat <- Trial_Long %>%
  left_join(New_dat, by = "Subject")

response_types <- unique(Long_dat$Response_Type)

# Plotting raw responses by subject
ggplot(Long_dat, aes(x = Trial, y = Cumulative_Response, group = Subject)) +
  geom_line(alpha = 0.2) +
  facet_wrap(~ Response_Type) +
  labs(
    title = "Individual Learning Curves by Strategy",
    x = "Trial",
    y = "Cumulative Response"
  ) +
  theme_minimal()


# Create storage lists
cumulative_gam_models <- list()
cumulative_fitted_data <- list()
cumulative_plots <- list()

for (resp_type in response_types) {
  
  data_i <- long_cumulative %>%
    filter(Response_Type == resp_type)
  
  gam_i <- gam(Cumulative_Response ~ s(Trial, bs = "cs", k = 5),
               data = data_i,
               family = gaussian)
  
  cumulative_gam_models[[resp_type]] <- gam_i
  
  cumulative_fitted_data[[resp_type]] <- data_i %>%
    mutate(Fitted = predict(gam_i, type = "response"))
  
  cumulative_plots[[resp_type]] <- ggplot(cumulative_fitted_data[[resp_type]], aes(x = Trial)) +
    geom_point(aes(y = Cumulative_Response), alpha = 0.3) +
    geom_line(aes(y = Fitted), size = 1.2, color = "darkgreen") +
    scale_y_continuous(limits = c(0, 8), breaks = 0:8) +
    labs(
      title = paste("Cumulative Learning Curve –", resp_type),
      x = "Trial",
      y = "Cumulative Responses (0–8)"
    ) +
    theme_minimal()
}

print(cumulative_plots[["Correct_Corner"]]) 
print(cumulative_plots[["Geo"]]) 
print(cumulative_plots[["Feat"]]) 
print(cumulative_plots[["Diagonal_Corner"]]) 
print(cumulative_plots[["Near_Corner"]]) 
print(cumulative_plots[["Far_Corner"]]) 

summary(cumulative_gam_models[["Correct_Corner"]])
# Est = 2.6, p < .001*** Adjusted R-square = 0.59 

summary(cumulative_gam_models[["Geo"]])
# Est = 2.34, p < .001*** Adjusted R-square = 0.80  

summary(cumulative_gam_models[["Feat"]])
# Est = 2.24, p < .001*** Adjusted R-square = 0.69 

summary(cumulative_gam_models[["Diagonal_Corner"]]) 
# Est = 1.78, p < .001*** Adjusted R-square =  0.21

summary(cumulative_gam_models[["Near_Corner"]]) 
# Est = 1.56, p < .001*** Adjusted R-square =  0.11

summary(cumulative_gam_models[["Far_Corner"]]) 
# Est = 1.41, p < .001*** Adjusted R-square =  0.074


# Subset to Look at Cumulative Combined Strategy Scores -------------------
correct_cumulative <- Long_dat %>%
  filter(Response_Type == "Correct_Corner")

# Testing GAM script will make the other models if it's a good fit
gam_test <- gam(Cumulative_Response ~ 
                      s(Trial, bs = "cs", k = 5) +         # nonlinear learning curve
                      s(Subject, bs = "re") +              # random intercepts
                      Right_RSC_Vol_scaled +               # fixed effects
                      Age_Months +
                      T1_Seconds +
                      Whole_Brain_Vol_scaled +
                      Child_Gender +
                      Parent_Ed_Cont,
                    data = correct_cumulative,
                    family = gaussian)

summary(gamm_correct)




