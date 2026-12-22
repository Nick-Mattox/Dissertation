library(dplyr)

Missing_dat <- read.csv("/path/to/Reorient_Tall_Data.csv")

# Create missingness indicators (1 = missing, 0 = observed)
# Reorientation Outcomes
Missing_dat$Missing_Correct_Corner <- ifelse(is.na(Missing_dat$Correct_Corner), 1, 0)
Missing_dat$Missing_Diagonal_Corner <- ifelse(is.na(Missing_dat$Diagonal_Corner), 1, 0)
Missing_dat$Missing_Near_Corner <- ifelse(is.na(Missing_dat$Near_Corner), 1, 0)
Missing_dat$Missing_Far_Corner <- ifelse(is.na(Missing_dat$Far_Corner), 1, 0)
Missing_dat$Missing_Geo <- ifelse(is.na(Missing_dat$Geo), 1, 0)
Missing_dat$Missing_Feat <- ifelse(is.na(Missing_dat$Feat), 1, 0)

# MRI measures
Missing_dat$Missing_Whole_Brain_Vol <- ifelse(is.na(Missing_dat$Whole_Brain_Vol), 1, 0)
Missing_dat$Missing_LA_Vol <- ifelse(is.na(Missing_dat$LA_Vol), 1, 0)
Missing_dat$Missing_RA_Vol <- ifelse(is.na(Missing_dat$RA_Vol), 1, 0)
Missing_dat$Missing_LP_Vol <- ifelse(is.na(Missing_dat$LP_Vol), 1, 0)
Missing_dat$Missing_RP_Vol <- ifelse(is.na(Missing_dat$RP_Vol), 1, 0)
Missing_dat$Missing_Total_Vol <- ifelse(is.na(Missing_dat$Total_Vol), 1, 0)
Missing_dat$Missing_Left_Vol <- ifelse(is.na(Missing_dat$Left_Vol), 1, 0)
Missing_dat$Missing_Right_Vol <- ifelse(is.na(Missing_dat$Right_Vol), 1, 0)
Missing_dat$Missing_Ant_Vol <- ifelse(is.na(Missing_dat$Ant_Vol), 1, 0)
Missing_dat$Missing_Post_Vol <- ifelse(is.na(Missing_dat$Post_Vol), 1, 0)

Missing_dat$Has_Scan <- ifelse(Missing_dat$Motion_Grade >= 1, 1, 0)
Missing_dat$Missing_Scan <- ifelse(is.na(Missing_dat$Has_Scan), 1, 0)

# Converting demographic variables to factors
Missing_dat$Child_Gender_F <- as.factor(Missing_dat$Child_Gender)
Missing_dat$Race_F <- as.factor(Missing_dat$Race)
Missing_dat$Ethnicity_F <- as.factor(Missing_dat$Ethnicity)

# Logistic Regression Models, Univariate  ---------------------------------
# Predicting Correct_Corner Missingness
CC_Age_Uni_Model <- glm(Missing_Correct_Corner ~ Age_Months, data = Missing_dat, family = binomial)
summary(CC_Age_Uni_Model) 
# Age is significant with negative beta

CC_Gender_Uni_Model <- glm(Missing_Correct_Corner ~ Child_Gender_F, data = Missing_dat, family = binomial)
summary(CC_Gender_Uni_Model) 
# gender isn't significant

CC_ParentEd_Uni_Model <- glm(Missing_Correct_Corner ~ Parent_Ed_Cont, data = Missing_dat, family = binomial)
summary(CC_ParentEd_Uni_Model) 
# not significant

CC_Race_Uni_Model <- glm(Missing_Correct_Corner ~ Race_F, data = Missing_dat, family = binomial)
summary(CC_Race_Uni_Model) 
# Race level 4 is significant

CC_Ethnicity_Uni_Model <- glm(Missing_Correct_Corner ~ Ethnicity_F, data = Missing_dat, family = binomial)
summary(CC_Ethnicity_Uni_Model) 
# Ethnicity level 4 is significant

# Predicting Diagonal_Corner Missingness, it's the same as correct corner 
DI_Age_Uni_Model <- glm(Missing_Diagonal_Corner ~ Age_Months, data = Missing_dat, family = binomial)
summary(DI_Age_Uni_Model) 
# Age is significant with negative beta

DI_Gender_Uni_Model <- glm(Missing_Diagonal_Corner ~ Child_Gender_F, data = Missing_dat, family = binomial)
summary(DI_Gender_Uni_Model) 
#  gender isn't significant

DI_ParentEd_Uni_Model <- glm(Missing_Diagonal_Corner ~ Parent_Ed_Cont, data = Missing_dat, family = binomial)
summary(DI_ParentEd_Uni_Model) 
# not significant

DI_Race_Uni_Model <- glm(Missing_Diagonal_Corner ~ Race_F, data = Missing_dat, family = binomial)
summary(DI_Race_Uni_Model) 
# 

DI_Ethnicity_Uni_Model <- glm(Missing_Diagonal_Corner ~ Ethnicity_F, data = Missing_dat, family = binomial)
summary(DI_Ethnicity_Uni_Model) 
# 

# Predicting Near_Corner Missingness
Near_Age_Uni_Model <- glm(Missing_Near_Corner ~ Age_Months, data = Missing_dat, family = binomial)
summary(Near_Age_Uni_Model) 
# 

Near_Gender_Uni_Model <- glm(Missing_Near_Corner ~ Child_Gender_F, data = Missing_dat, family = binomial)
summary(Near_Gender_Uni_Model) 
# 

Near_ParentEd_Uni_Model <- glm(Missing_Near_Corner ~ Parent_Ed_Cont, data = Missing_dat, family = binomial)
summary(Near_ParentEd_Uni_Model) 
# 

Near_Race_Uni_Model <- glm(Missing_Near_Corner ~ Race_F, data = Missing_dat, family = binomial)
summary(Near_Race_Uni_Model) 
# 

Near_Ethnicity_Uni_Model <- glm(Missing_Near_Corner ~ Ethnicity_F, data = Missing_dat, family = binomial)
summary(Near_Ethnicity_Uni_Model) 
# 

# Predicting Far_Corner Missingness
Far_Age_Uni_Model <- glm(Missing_Far_Corner ~ Age_Months, data = Missing_dat, family = binomial)
summary(Far_Age_Uni_Model) 
# 

Far_Gender_Uni_Model <- glm(Missing_Far_Corner ~ Child_Gender_F, data = Missing_dat, family = binomial)
summary(Far_Gender_Uni_Model) 
# 

Far_ParentEd_Uni_Model <- glm(Missing_Far_Corner ~ Parent_Ed_Cont, data = Missing_dat, family = binomial)
summary(Far_ParentEd_Uni_Model) 
# 

Far_Race_Uni_Model <- glm(Missing_Far_Corner ~ Race_F, data = Missing_dat, family = binomial)
summary(Far_Race_Uni_Model) 
# 

Far_Ethnicity_Uni_Model <- glm(Missing_Far_Corner ~ Ethnicity_F, data = Missing_dat, family = binomial)
summary(Far_Ethnicity_Uni_Model) 
# 

# Predicting Geo Missingness
Geo_Age_Uni_Model <- glm(Missing_Geo ~ Age_Months, data = Missing_dat, family = binomial)
summary(Geo_Age_Uni_Model) 
# 

Geo_Gender_Uni_Model <- glm(Missing_Geo ~ Child_Gender_F, data = Missing_dat, family = binomial)
summary(Geo_Gender_Uni_Model) 
# 

Geo_ParentEd_Uni_Model <- glm(Missing_Geo ~ Parent_Ed_Cont, data = Missing_dat, family = binomial)
summary(Geo_ParentEd_Uni_Model) 
# 

Geo_Race_Uni_Model <- glm(Missing_Geo ~ Race_F, data = Missing_dat, family = binomial)
summary(Geo_Race_Uni_Model) 
# 

Geo_Ethnicity_Uni_Model <- glm(Missing_Geo ~ Ethnicity_F, data = Missing_dat, family = binomial)
summary(Geo_Ethnicity_Uni_Model) 
# 

# Predicting Feat Missingness
Feat_Age_Uni_Model <- glm(Missing_Feat ~ Age_Months, data = Missing_dat, family = binomial)
summary(Feat_Age_Uni_Model) 
# 

Feat_Gender_Uni_Model <- glm(Missing_Feat ~ Child_Gender_F, data = Missing_dat, family = binomial)
summary(Feat_Gender_Uni_Model) 
# 

Feat_ParentEd_Uni_Model <- glm(Missing_Feat ~ Parent_Ed_Cont, data = Missing_dat, family = binomial)
summary(Feat_ParentEd_Uni_Model) 
# 

Feat_Race_Uni_Model <- glm(Missing_Feat ~ Race_F, data = Missing_dat, family = binomial)
summary(Feat_Race_Uni_Model) 
# 

Feat_Ethnicity_Uni_Model <- glm(Missing_Feat ~ Ethnicity_F, data = Missing_dat, family = binomial)
summary(Feat_Ethnicity_Uni_Model) 
# 

# Predicting MRI Missingness 
Scan_Age_Uni_Model <- glm(Missing_Scan ~ Age_Months, data = Missing_dat, family = binomial)
summary(Scan_Age_Uni_Model) 
# significant

Scan_Gender_Uni_Model <- glm(Missing_Scan ~ Child_Gender_F, data = Missing_dat, family = binomial)
summary(Scan_Gender_Uni_Model) 
# significant

Scan_ParentEd_Uni_Model <- glm(Missing_Scan ~ Parent_Ed_Cont, data = Missing_dat, family = binomial)
summary(Scan_ParentEd_Uni_Model) 
# NS

Scan_Race_Uni_Model <- glm(Missing_Scan ~ Race_F, data = Missing_dat, family = binomial)
summary(Scan_Race_Uni_Model) 
# Race 2 and Race 4 are significant

Scan_Ethnicity_Uni_Model <- glm(Missing_Scan ~ Ethnicity_F, data = Missing_dat, family = binomial)
summary(Scan_Ethnicity_Uni_Model) 
# Ethnicity 2 and 5 are significant


# Logistic Regression Models, Multivariate ------------------------------------------------------------
CC_Multi_Model <- glm(Missing_Correct_Corner ~ Age_Months + Child_Gender_F + Parent_Ed_Cont +
                        Race_F + Ethnicity_F, data = Missing_dat, family = binomial)
summary(CC_Multi_Model) 
# Age, parent ed, Race 4, and Ethnicity 4 are all significant

Scan_Multi_Model <- glm(Missing_Scan ~ Age_Months + Child_Gender_F + Parent_Ed_Cont +
                        Race_F + Ethnicity_F, data = Missing_dat, family = binomial)
summary(Scan_Multi_Model) 
# Age, child gender, parent ed, Race 2, Race 4, Ethnicity 2, Ethnicity 4, and Ethnicity 5 are significant





