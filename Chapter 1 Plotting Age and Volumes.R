library(ggplot2)
library(ggpubr)
library(reghelper)
library(dplyr)

Plot_dat <- read.csv("/Users/nickmattox/Library/CloudStorage/OneDrive-FloridaInternationalUniversity/Probit Models/Probit Dataset Original.csv")

Plot_Final <- subset(Plot_dat, Reorientation_Total_Trials == 8 &
                         !is.na(Whole_Brain_Vol) & !is.na(LA_Vol))

mean(Plot_dat$Age_Months) # 67.64
sd(Plot_dat$Age_Months) # 10.62

table(Plot_dat$Handedness)

Plot_dat$Child_Gender <- factor(Plot_dat$Child_Gender, levels = c(0,1))


# Plotting By Whole Brain Volume ------------------------------------------------------
# Left Anterior volume
LA_WBV_Model <- lm(LA_Vol ~ Whole_Brain_Vol, data = Plot_Final)
summary(LA_WBV_Model)

# Add standardized residuals and flag outliers
LA_WBV_dat <- Plot_Final %>%
  mutate(
    resid_std = rstandard(LA_WBV_Model),
    outlier = abs(resid_std) > 2  # Flag as outlier if standardized residual > 2
  )

# Plot LA_Vol against Whole_Brain_Vol
ggplot(LA_WBV_dat, aes(x = Whole_Brain_Vol, y = LA_Vol)) +
  geom_point(aes(color = factor(Child_Gender)), size = 3, alpha = 0.7) +
  geom_smooth(method = "lm", se = FALSE, color = "black") +
  # Label outliers
  geom_text(
    data = subset(LA_WBV_dat, outlier),
    aes(label = Subject),
    vjust = -1.2, hjust = 0.5, size = 3
  ) +
  labs(
    x = "Whole Brain Volume",
    y = "LA Volume",
    title = "Left Anterior Hippocampus vs Whole Brain Volume",
    color = "Sex"
  ) +
  scale_color_manual(values = c("red", "blue"),
                     labels = c("Female", "Male")) +
  theme_minimal()


# Right Anterior volume
RA_WBV_Model <- lm(RA_Vol ~ Whole_Brain_Vol, data = Plot_Final)
summary(RA_WBV_Model)

# Add standardized residuals and flag outliers
RA_WBV_dat <- Plot_Final %>%
  mutate(
    resid_std = rstandard(RA_WBV_Model),
    outlier = abs(resid_std) > 2  # Flag as outlier if standardized residual > 2
  )

# Plot RA_Vol against Whole_Brain_Vol
ggplot(RA_WBV_dat, aes(x = Whole_Brain_Vol, y = RA_Vol)) +
  geom_point(aes(color = factor(Child_Gender)), size = 3, alpha = 0.7) +
  geom_smooth(method = "lm", se = FALSE, color = "black") +
  # Label outliers
  geom_text(
    data = subset(RA_WBV_dat, outlier),
    aes(label = Subject),
    vjust = -1.2, hjust = 0.5, size = 3
  ) +
  labs(
    x = "Whole Brain Volume",
    y = "RA Volume",
    title = "Right Anterior Hippocampus vs Whole Brain Volume",
    color = "Sex"
  ) +
  scale_color_manual(values = c("red", "blue"),
                     labels = c("Female", "Male")) +
  theme_minimal()


# Left Posterior volume
LP_WBV_Model <- lm(LP_Vol ~ Whole_Brain_Vol, data = Plot_Final)
summary(LP_WBV_Model)

# Add standardized residuals and flag outliers
LP_WBV_dat <- Plot_Final %>%
  mutate(
    resid_std = rstandard(LP_WBV_Model),
    outlier = abs(resid_std) > 2  # Flag as outlier if standardized residual > 2
  )

# Plot LP_Vol against Whole_Brain_Vol
ggplot(LP_WBV_dat, aes(x = Whole_Brain_Vol, y = LP_Vol)) +
  geom_point(aes(color = factor(Child_Gender)), size = 3, alpha = 0.7) +
  geom_smooth(method = "lm", se = FALSE, color = "black") +
  # Label outliers
  geom_text(
    data = subset(LP_WBV_dat, outlier),
    aes(label = Subject),
    vjust = -1.2, hjust = 0.5, size = 3
  ) +
  labs(
    x = "Whole Brain Volume",
    y = "LP Volume",
    title = "Left Posterior Hippocampus vs Whole Brain Volume",
    color = "Sex"
  ) +
  scale_color_manual(values = c("red", "blue"),
                     labels = c("Female", "Male")) +
  theme_minimal()


# Right Anterior volume
RP_WBV_Model <- lm(RP_Vol ~ Whole_Brain_Vol, data = Plot_Final)
summary(RP_WBV_Model)

# Add standardized residuals and flag outliers
RP_WBV_dat <- Plot_Final %>%
  mutate(
    resid_std = rstandard(RP_WBV_Model),
    outlier = abs(resid_std) > 2  # Flag as outlier if standardized residual > 2
  )

# Plot RP_Vol against Whole_Brain_Vol
ggplot(RP_WBV_dat, aes(x = Whole_Brain_Vol, y = RP_Vol)) +
  geom_point(aes(color = factor(Child_Gender)), size = 3, alpha = 0.7) +
  geom_smooth(method = "lm", se = FALSE, color = "black") +
  # Label outliers
  geom_text(
    data = subset(RP_WBV_dat, outlier),
    aes(label = Subject),
    vjust = -1.2, hjust = 0.5, size = 3
  ) +
  labs(
    x = "Whole Brain Volume",
    y = "RP Volume",
    title = "Right Posterior Hippocampus vs Whole Brain Volume",
    color = "Sex"
  ) +
  scale_color_manual(values = c("red", "blue"),
                     labels = c("Female", "Male")) +
  theme_minimal()

# Left PHG volume
L_PHG_WBV_Model <- lm(Left_PHG_Vol ~ Whole_Brain_Vol, data = Plot_Final)
summary(L_PHG_WBV_Model)

# Add standardized residuals and flag outliers
L_PHG_WBV_dat <- Plot_Final %>%
  mutate(
    resid_std = rstandard(L_PHG_WBV_Model),
    outlier = abs(resid_std) > 2  # Flag as outlier if standardized residual > 2
  )

# Plot Left_PHG_Vol against Whole_Brain_Vol
ggplot(L_PHG_WBV_dat, aes(x = Whole_Brain_Vol, y = Left_PHG_Vol)) +
  geom_point(aes(color = factor(Child_Gender)), size = 3, alpha = 0.7) +
  geom_smooth(method = "lm", se = FALSE, color = "black") +
  # Label outliers
  geom_text(
    data = subset(L_PHG_WBV_dat, outlier),
    aes(label = Subject),
    vjust = -1.2, hjust = 0.5, size = 3
  ) +
  labs(
    x = "Whole Brain Volume",
    y = "L PHG Volume",
    title = "Left PHG vs Whole Brain Volume",
    color = "Sex"
  ) +
  scale_color_manual(values = c("red", "blue"),
                     labels = c("Female", "Male")) +
  theme_minimal()

L_RSC_WBV_Model <- lm(Left_RSC_Vol ~ Whole_Brain_Vol, data = Plot_Final)
summary(L_RSC_WBV_Model)

# Add standardized residuals and flag outliers
L_RSC_WBV_dat <- Plot_Final %>%
  mutate(
    resid_std = rstandard(L_RSC_WBV_Model),
    outlier = abs(resid_std) > 2  # Flag as outlier if standardized residual > 2
  )

# Plot Left_RSC_Vol against Whole_Brain_Vol
ggplot(L_RSC_WBV_dat, aes(x = Whole_Brain_Vol, y = Left_RSC_Vol)) +
  geom_point(aes(color = factor(Child_Gender)), size = 3, alpha = 0.7) +
  geom_smooth(method = "lm", se = FALSE, color = "black") +
  # Label outliers
  geom_text(
    data = subset(L_RSC_WBV_dat, outlier),
    aes(label = Subject),
    vjust = -1.2, hjust = 0.5, size = 3
  ) +
  labs(
    x = "Whole Brain Volume",
    y = "L RSC Volume",
    title = "Left RSC vs Whole Brain Volume",
    color = "Sex"
  ) +
  scale_color_manual(values = c("red", "blue"),
                     labels = c("Female", "Male")) +
  theme_minimal()



# Right RSC volume
R_RSC_WBV_Model <- lm(Right_RSC_Vol ~ Whole_Brain_Vol, data = Plot_Final)
summary(R_RSC_WBV_Model)

# Add standardized residuals and flag outliers
R_RSC_WBV_dat <- Plot_Final %>%
  mutate(
    resid_std = rstandard(R_RSC_WBV_Model),
    outlier = abs(resid_std) > 2  # Flag as outlier if standardized residual > 2
  )

# Plot Right_RSC_Vol against Whole_Brain_Vol
ggplot(R_RSC_WBV_dat, aes(x = Whole_Brain_Vol, y = Right_RSC_Vol)) +
  geom_point(aes(color = factor(Child_Gender)), size = 3, alpha = 0.7) +
  geom_smooth(method = "lm", se = FALSE, color = "black") +
  # Label outliers
  geom_text(
    data = subset(R_RSC_WBV_dat, outlier),
    aes(label = Subject),
    vjust = -1.2, hjust = 0.5, size = 3
  ) +
  labs(
    x = "Whole Brain Volume",
    y = "L RSC Volume",
    title = "Right RSC vs Whole Brain Volume",
    color = "Sex"
  ) +
  scale_color_manual(values = c("red", "blue"),
                     labels = c("Female", "Male")) +
  theme_minimal()

# Plotting Volume Data by Age and Sex ----------------------------------------------------
LA_Test_Model <- lm(LA_Vol ~ Child_Gender*Age_Months, data = Plot_Final, na.rm = TRUE)
summary(LA_Test_Model, standardized = TRUE)
simple_slopes(LA_Test_Model, levels = list(Child_Gender = c(0, 1)))

LA_dat <- Plot_Final %>%
  mutate(
    resid_std = rstandard(LA_Test_Model),
    outlier = abs(resid_std) > 2  # Flag as outlier if standardized residual > 2
  )

# Plot
ggplot(LA_dat, aes(x = Age_Months, y = LA_Vol, color = factor(Child_Gender))) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "lm", aes(group = Child_Gender), se = FALSE) +
  # Add labels only for outliers
  geom_text(
    data = subset(LA_dat, outlier),
    aes(label = Subject),
    vjust = -1.2, hjust = 0.5, size = 3
  ) +
  labs(
    x = "Age (Months)", 
    y = "LA Volume",
    title = "Age Predicting Left Anterior Hippocampus Volume by Sex",
    color = "Sex"
  ) +
  scale_color_manual(values = c("red", "blue"),
                     labels = c("Female", "Male")) +
  theme_minimal()

RA_Test_Model <- lm(RA_Vol ~ Child_Gender*Age_Months, data = Plot_Final, na.rm = TRUE)
summary(RA_Test_Model, standardized = TRUE)
simple_slopes(RA_Test_Model, levels = list(Child_Gender = c(0, 1)))

RA_dat <- Plot_Final %>%
  mutate(
    resid_std = rstandard(RA_Test_Model),
    outlier = abs(resid_std) > 2  # Flag as outlier if standardized residual > 2
  )

# Plot
ggplot(RA_dat, aes(x = Age_Months, y = RA_Vol, color = factor(Child_Gender))) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "lm", aes(group = Child_Gender), se = FALSE) +
  # Add labels only for outliers
  geom_text(
    data = subset(RA_dat, outlier),
    aes(label = Subject),
    vjust = -1.2, hjust = 0.5, size = 3
  ) +
  labs(
    x = "Age (Months)", 
    y = "RA Volume",
    title = "Age Predicting Right Anterior Hippocampus Volume by Sex",
    color = "Sex"
  ) +
  scale_color_manual(values = c("red", "blue"),
                     labels = c("Female", "Male")) +
  theme_minimal()


LP_Test_Model <- lm(LP_Vol ~ Child_Gender*Age_Months, data = Plot_Final, na.rm = TRUE)
summary(LP_Test_Model, standardized = TRUE)
simple_slopes(LP_Test_Model, levels = list(Child_Gender = c(0, 1)))

LP_dat <- Plot_Final %>%
  mutate(
    resid_std = rstandard(LP_Test_Model),
    outlier = abs(resid_std) > 2  # Flag as outlier if standardized residual > 2
  )

# Plot
ggplot(LP_dat, aes(x = Age_Months, y = LP_Vol, color = factor(Child_Gender))) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "lm", aes(group = Child_Gender), se = FALSE) +
  # Add labels only for outliers
  geom_text(
    data = subset(LP_dat, outlier),
    aes(label = Subject),
    vjust = -1.2, hjust = 0.5, size = 3
  ) +
  labs(
    x = "Age (Months)", 
    y = "LA Volume",
    title = "Age Predicting Left Posterior Hippocampus Volume by Sex",
    color = "Sex"
  ) +
  scale_color_manual(values = c("red", "blue"),
                     labels = c("Female", "Male")) +
  theme_minimal()

RP_Test_Model <- lm(RP_Vol ~ Child_Gender*Age_Months, data = Plot_Final, na.rm = TRUE)
summary(RP_Test_Model, standardized = TRUE)
simple_slopes(RP_Test_Model, levels = list(Child_Gender = c(0, 1)))

RP_dat <- Plot_Final %>%
  mutate(
    resid_std = rstandard(RP_Test_Model),
    outlier = abs(resid_std) > 2  # Flag as outlier if standardized residual > 2
  )

# Plot
ggplot(RP_dat, aes(x = Age_Months, y = RP_Vol, color = factor(Child_Gender))) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "lm", aes(group = Child_Gender), se = FALSE) +
  # Add labels only for outliers
  geom_text(
    data = subset(RP_dat, outlier),
    aes(label = Subject),
    vjust = -1.2, hjust = 0.5, size = 3
  ) +
  labs(
    x = "Age (Months)", 
    y = "RA Volume",
    title = "Age Predicting Right Posterior Hippocampus Volume by Sex",
    color = "Sex"
  ) +
  scale_color_manual(values = c("red", "blue"),
                     labels = c("Female", "Male")) +
  theme_minimal()


L_PHG_Test_Model <- lm(Left_PHG_Vol ~ Child_Gender*Age_Months, data = Plot_Final, na.rm = TRUE)
summary(L_PHG_Test_Model, standardized = TRUE)
simple_slopes(L_PHG_Test_Model, levels = list(Child_Gender = c(0, 1)))

L_PHG_dat <- Plot_Final %>%
  mutate(
    resid_std = rstandard(L_PHG_Test_Model),
    outlier = abs(resid_std) > 2  # Flag as outlier if standardized residual > 2
  )

# Plot
ggplot(L_PHG_dat, aes(x = Age_Months, y = Left_PHG_Vol, color = factor(Child_Gender))) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "lm", aes(group = Child_Gender), se = FALSE) +
  # Add labels only for outliers
  geom_text(
    data = subset(L_PHG_dat, outlier),
    aes(label = Subject),
    vjust = -1.2, hjust = 0.5, size = 3
  ) +
  labs(
    x = "Age (Months)", 
    y = "L PHG Volume",
    title = "Age Predicting Left Parahippocampus Volume by Sex",
    color = "Sex"
  ) +
  scale_color_manual(values = c("red", "blue"),
                     labels = c("Female", "Male")) +
  theme_minimal()

R_PHG_Test_Model <- lm(Right_PHG_Vol ~ Child_Gender*Age_Months, data = Plot_Final, na.rm = TRUE)
summary(R_PHG_Test_Model, standardized = TRUE)
simple_slopes(R_PHG_Test_Model, levels = list(Child_Gender = c(0, 1)))

R_PHG_dat <- Plot_Final %>%
  mutate(
    resid_std = rstandard(R_PHG_Test_Model),
    outlier = abs(resid_std) > 2  # Flag as outlier if standardized residual > 2
  )

# Plot
ggplot(R_PHG_dat, aes(x = Age_Months, y = Right_PHG_Vol, color = factor(Child_Gender))) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "lm", aes(group = Child_Gender), se = FALSE) +
  # Add labels only for outliers
  geom_text(
    data = subset(R_PHG_dat, outlier),
    aes(label = Subject),
    vjust = -1.2, hjust = 0.5, size = 3
  ) +
  labs(
    x = "Age (Months)", 
    y = "R PHG Volume",
    title = "Age Predicting Right Parahippocampus Volume by Sex",
    color = "Sex"
  ) +
  scale_color_manual(values = c("red", "blue"),
                     labels = c("Female", "Male")) +
  theme_minimal()


L_RSC_Test_Model <- lm(Left_RSC_Vol ~ Child_Gender*Age_Months, data = Plot_Final, na.rm = TRUE)
summary(L_RSC_Test_Model, standardized = TRUE)
simple_slopes(L_RSC_Test_Model, levels = list(Child_Gender = c(0, 1)))

L_RSC_dat <- Plot_Final %>%
  mutate(
    resid_std = rstandard(L_RSC_Test_Model),
    outlier = abs(resid_std) > 2  # Flag as outlier if standardized residual > 2
  )

# Plot
ggplot(L_RSC_dat, aes(x = Age_Months, y = Left_RSC_Vol, color = factor(Child_Gender))) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "lm", aes(group = Child_Gender), se = FALSE) +
  # Add labels only for outliers
  geom_text(
    data = subset(L_RSC_dat, outlier),
    aes(label = Subject),
    vjust = -1.2, hjust = 0.5, size = 3
  ) +
  labs(
    x = "Age (Months)", 
    y = "L RSC Volume",
    title = "Age Predicting Left Retrosplenial Cortex Volume by Sex",
    color = "Sex"
  ) +
  scale_color_manual(values = c("red", "blue"),
                     labels = c("Female", "Male")) +
  theme_minimal()

R_RSC_Test_Model <- lm(Right_RSC_Vol ~ Child_Gender*Age_Months, data = Plot_Final, na.rm = TRUE)
summary(R_RSC_Test_Model, standardized = TRUE)
simple_slopes(R_RSC_Test_Model, levels = list(Child_Gender = c(0, 1)))

R_RSC_dat <- Plot_Final %>%
  mutate(
    resid_std = rstandard(R_RSC_Test_Model),
    outlier = abs(resid_std) > 2  # Flag as outlier if standardized residual > 2
  )

# Plot
ggplot(R_RSC_dat, aes(x = Age_Months, y = Right_RSC_Vol, color = factor(Child_Gender))) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "lm", aes(group = Child_Gender), se = FALSE) +
  # Add labels only for outliers
  geom_text(
    data = subset(R_RSC_dat, outlier),
    aes(label = Subject),
    vjust = -1.2, hjust = 0.5, size = 3
  ) +
  labs(
    x = "Age (Months)", 
    y = "R RSC Volume",
    title = "Age Predicting Right Retrosplenial Cortex Volume by Sex",
    color = "Sex"
  ) +
  scale_color_manual(values = c("red", "blue"),
                     labels = c("Female", "Male")) +
  theme_minimal()


ICV_Test_Model <- lm(Whole_Brain_Vol ~ Child_Gender*Age_Months, data = Plot_Final, na.rm = TRUE)
summary(ICV_Test_Model, )
simple_slopes(ICV_Test_Model, levels = list(Child_Gender = c(0, 1)))

ICV_dat <- Plot_Final %>%
  mutate(
    resid_std = rstandard(ICV_Test_Model),
    outlier = abs(resid_std) > 2  # Flag as outlier if standardized residual > 2
  )

# Plot
ggplot(ICV_dat, aes(x = Age_Months, y = Whole_Brain_Vol, color = factor(Child_Gender))) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "lm", aes(group = Child_Gender), se = FALSE) +
  # Add labels only for outliers
  geom_text(
    data = subset(ICV_dat, outlier),
    aes(label = Subject),
    vjust = -1.2, hjust = 0.5, size = 3
  ) +
  labs(
    x = "Age (Months)", 
    y = "Whole Brain Volume",
    title = "Age Predicting Whole Brain Volume by Sex",
    color = "Sex"
  ) +
  scale_color_manual(values = c("red", "blue"),
                     labels = c("Female", "Male")) +
  theme_minimal()
# Plotting By Scan Time ------------------------------------------------------
# Left Anterior volume
LA_Time_Model <- lm(LA_Vol ~ T1_Seconds, data = Plot_Final)
summary(LA_Time_Model)

# Add standardized residuals and flag outliers
LA_Time_dat <- Plot_Final %>%
  mutate(
    resid_std = rstandard(LA_Time_Model),
    outlier = abs(resid_std) > 2  # Flag as outlier if standardized residual > 2
  )

# Plot LA_Vol against T1_Seconds
ggplot(LA_Time_dat, aes(x = T1_Seconds, y = LA_Vol)) +
  geom_point(aes(color = factor(Child_Gender)), size = 3, alpha = 0.7) +
  geom_smooth(method = "lm", se = FALSE, color = "black") +
  # Label outliers
  geom_text(
    data = subset(LA_Time_dat, outlier),
    aes(label = Subject),
    vjust = -1.2, hjust = 0.5, size = 3
  ) +
  labs(
    x = "Scan Time",
    y = "LA Volume",
    title = "Left Anterior Hippocampus vs Scan Time",
    color = "Sex"
  ) +
  scale_color_manual(values = c("red", "blue"),
                     labels = c("Female", "Male")) +
  theme_minimal()


# Right Anterior volume
RA_Time_Model <- lm(RA_Vol ~ T1_Seconds, data = Plot_Final)
summary(RA_Time_Model)

# Add standardized residuals and flag outliers
RA_Time_dat <- Plot_Final %>%
  mutate(
    resid_std = rstandard(RA_Time_Model),
    outlier = abs(resid_std) > 2  # Flag as outlier if standardized residual > 2
  )

# Plot RA_Vol against T1_Seconds
ggplot(RA_Time_dat, aes(x = T1_Seconds, y = RA_Vol)) +
  geom_point(aes(color = factor(Child_Gender)), size = 3, alpha = 0.7) +
  geom_smooth(method = "lm", se = FALSE, color = "black") +
  # Label outliers
  geom_text(
    data = subset(RA_Time_dat, outlier),
    aes(label = Subject),
    vjust = -1.2, hjust = 0.5, size = 3
  ) +
  labs(
    x = "Scan Time",
    y = "RA Volume",
    title = "Right Anterior Hippocampus vs Scan Time",
    color = "Sex"
  ) +
  scale_color_manual(values = c("red", "blue"),
                     labels = c("Female", "Male")) +
  theme_minimal()


# Left Posterior volume
LP_Time_Model <- lm(LP_Vol ~ T1_Seconds, data = Plot_Final)
summary(LP_Time_Model)

# Add standardized residuals and flag outliers
LP_Time_dat <- Plot_Final %>%
  mutate(
    resid_std = rstandard(LP_Time_Model),
    outlier = abs(resid_std) > 2  # Flag as outlier if standardized residual > 2
  )

# Plot LP_Vol against T1_Seconds
ggplot(LP_Time_dat, aes(x = T1_Seconds, y = LP_Vol)) +
  geom_point(aes(color = factor(Child_Gender)), size = 3, alpha = 0.7) +
  geom_smooth(method = "lm", se = FALSE, color = "black") +
  # Label outliers
  geom_text(
    data = subset(LP_Time_dat, outlier),
    aes(label = Subject),
    vjust = -1.2, hjust = 0.5, size = 3
  ) +
  labs(
    x = "Scan Time",
    y = "LP Volume",
    title = "Left Posterior Hippocampus vs Scan Time",
    color = "Sex"
  ) +
  scale_color_manual(values = c("red", "blue"),
                     labels = c("Female", "Male")) +
  theme_minimal()


# Right Anterior volume
RP_Time_Model <- lm(RP_Vol ~ T1_Seconds, data = Plot_Final)
summary(RP_Time_Model)

# Add standardized residuals and flag outliers
RP_Time_dat <- Plot_Final %>%
  mutate(
    resid_std = rstandard(RP_Time_Model),
    outlier = abs(resid_std) > 2  # Flag as outlier if standardized residual > 2
  )

# Plot RP_Vol against T1_Seconds
ggplot(RP_Time_dat, aes(x = T1_Seconds, y = RP_Vol)) +
  geom_point(aes(color = factor(Child_Gender)), size = 3, alpha = 0.7) +
  geom_smooth(method = "lm", se = FALSE, color = "black") +
  # Label outliers
  geom_text(
    data = subset(RP_Time_dat, outlier),
    aes(label = Subject),
    vjust = -1.2, hjust = 0.5, size = 3
  ) +
  labs(
    x = "Scan Time",
    y = "RP Volume",
    title = "Right Posterior Hippocampus vs Scan Time",
    color = "Sex"
  ) +
  scale_color_manual(values = c("red", "blue"),
                     labels = c("Female", "Male")) +
  theme_minimal()

# Left PHG volume
L_PHG_Time_Model <- lm(Left_PHG_Vol ~ T1_Seconds, data = Plot_Final)
summary(L_PHG_Time_Model)

# Add standardized residuals and flag outliers
L_PHG_Time_dat <- Plot_Final %>%
  mutate(
    resid_std = rstandard(L_PHG_Time_Model),
    outlier = abs(resid_std) > 2  # Flag as outlier if standardized residual > 2
  )

# Plot Left_PHG_Vol against T1_Seconds
ggplot(L_PHG_Time_dat, aes(x = T1_Seconds, y = Left_PHG_Vol)) +
  geom_point(aes(color = factor(Child_Gender)), size = 3, alpha = 0.7) +
  geom_smooth(method = "lm", se = FALSE, color = "black") +
  # Label outliers
  geom_text(
    data = subset(L_PHG_Time_dat, outlier),
    aes(label = Subject),
    vjust = -1.2, hjust = 0.5, size = 3
  ) +
  labs(
    x = "Scan Time",
    y = "L PHG Volume",
    title = "Left PHG vs Scan Time",
    color = "Sex"
  ) +
  scale_color_manual(values = c("red", "blue"),
                     labels = c("Female", "Male")) +
  theme_minimal()

L_RSC_Time_Model <- lm(Left_RSC_Vol ~ T1_Seconds, data = Plot_Final)
summary(L_RSC_Time_Model)

# Add standardized residuals and flag outliers
L_RSC_Time_dat <- Plot_Final %>%
  mutate(
    resid_std = rstandard(L_RSC_Time_Model),
    outlier = abs(resid_std) > 2  # Flag as outlier if standardized residual > 2
  )

# Plot Left_RSC_Vol against T1_Seconds
ggplot(L_RSC_Time_dat, aes(x = T1_Seconds, y = Left_RSC_Vol)) +
  geom_point(aes(color = factor(Child_Gender)), size = 3, alpha = 0.7) +
  geom_smooth(method = "lm", se = FALSE, color = "black") +
  # Label outliers
  geom_text(
    data = subset(L_RSC_Time_dat, outlier),
    aes(label = Subject),
    vjust = -1.2, hjust = 0.5, size = 3
  ) +
  labs(
    x = "Scan Time",
    y = "L RSC Volume",
    title = "Left RSC vs Scan Time",
    color = "Sex"
  ) +
  scale_color_manual(values = c("red", "blue"),
                     labels = c("Female", "Male")) +
  theme_minimal()



# Right RSC volume
R_RSC_Time_Model <- lm(Right_RSC_Vol ~ T1_Seconds, data = Plot_Final)
summary(R_RSC_Time_Model)

# Add standardized residuals and flag outliers
R_RSC_Time_dat <- Plot_Final %>%
  mutate(
    resid_std = rstandard(R_RSC_Time_Model),
    outlier = abs(resid_std) > 2  # Flag as outlier if standardized residual > 2
  )

# Plot Right_RSC_Vol against T1_Seconds
ggplot(R_RSC_Time_dat, aes(x = T1_Seconds, y = Right_RSC_Vol)) +
  geom_point(aes(color = factor(Child_Gender)), size = 3, alpha = 0.7) +
  geom_smooth(method = "lm", se = FALSE, color = "black") +
  # Label outliers
  geom_text(
    data = subset(R_RSC_Time_dat, outlier),
    aes(label = Subject),
    vjust = -1.2, hjust = 0.5, size = 3
  ) +
  labs(
    x = "Scan Time",
    y = "L RSC Volume",
    title = "Right RSC vs Scan Time",
    color = "Sex"
  ) +
  scale_color_manual(values = c("red", "blue"),
                     labels = c("Female", "Male")) +
  theme_minimal()



# Whole Brain volume
WBV_Time_Model <- lm(Whole_Brain_Vol ~ T1_Seconds, data = Plot_Final)
summary(WBV_Time_Model)

# Add standardized residuals and flag outliers
WBV_Time_dat <- Plot_Final %>%
  mutate(
    resid_std = rstandard(R_RSC_Time_Model),
    outlier = abs(resid_std) > 2  # Flag as outlier if standardized residual > 2
  )

# Plot Whole Brain Vol against T1_Seconds
ggplot(WBV_Time_dat, aes(x = T1_Seconds, y = Whole_Brain_Vol)) +
  geom_point(aes(color = factor(Child_Gender)), size = 3, alpha = 0.7) +
  geom_smooth(method = "lm", se = FALSE, color = "black") +
  # Label outliers
  geom_text(
    data = subset(WBV_Time_dat, outlier),
    aes(label = Subject),
    vjust = -1.2, hjust = 0.5, size = 3
  ) +
  labs(
    x = "Scan Time",
    y = "Whole Brain Volume",
    title = "Whole Brain Volume vs Scan Time",
    color = "Sex"
  ) +
  scale_color_manual(values = c("red", "blue"),
                     labels = c("Female", "Male")) +
  theme_minimal()

