library(rblimp)
library(misty)

RSI_dat <- read.csv("/path/to/GM_RSI_Original.csv")

vars_to_scale <- c(
  "Age_Months","Mean_FD",
  "LA_Vol", "RA_Vol", "LP_Vol", "RP_Vol", "Left_RSC_Vol", 
  "Right_RSC_Vol", "Left_PHG_Vol", "Right_PHG_Vol", 
  "LA_HNI","RA_HNI","LP_HNI","RP_HNI",
  "Left_RSC_HNI","Right_RSC_HNI",
  "Left_PHG_HNI","Right_PHG_HNI",
  "LA_HNT","RA_HNT","LP_HNT","RP_HNT",
  "Left_RSC_HNT","Right_RSC_HNT",
  "Left_PHG_HNT","Right_PHG_HNT",
  "LA_RND","RA_RND","LP_RND","RP_RND",
  "Left_RSC_RND","Right_RSC_RND",
  "Left_PHG_RND","Right_PHG_RND",
  "LA_RNI","RA_RNI","LP_RNI","RP_RNI",
  "Left_RSC_RNI","Right_RSC_RNI",
  "Left_PHG_RNI","Right_PHG_RNI",
  "LA_RNT","RA_RNT","LP_RNT","RP_RNT",
  "Left_RSC_RNT","Right_RSC_RNT",
  "Left_PHG_RNT","Right_PHG_RNT"
)

RSI_dat[vars_to_scale] <- scale(RSI_dat[vars_to_scale])

write.csv(RSI_dat, "/Path/To/GM RSI Scaled.csv", row.names=FALSE)


Scaled_Geo_HNI_FCS_input <- '
DATA: //Path/To/GM RSI Scaled.csv;
FIXED:
Age_Months
Child_Gender;
Parent_Ed_Cont;
Race;
Ethnicity;
ORDINAL: 
Geometric_Strategy;
Parent_Ed_Cont; 
NOMINAL:
Child_Gender;
FCS: Age_Months Parent_Ed_Cont Child_Gender Geometric_Strategy Mean_FD LA_HNI RA_HNI LP_HNI RP_HNI Left_RSC_HNI Right_RSC_HNI Left_PHG_HNI Right_PHG_HNI;
MISSING: NA;
SEED: 123456;
BURN: 75000;
ITERATIONS: 100000;
OPTIONS: labels;
NIMPS: 100;
SAVE: stacked = /Users/nickmattox/Library/CloudStorage/OneDrive-FloridaInternationalUniversity/Chapter 2- Gray Matter Diffusion/Updated Chapter 2 Files April 2026/Updated Blimp/Blimp Data/Scaled Geo HNI Data*.csv;
'

blimp(Scaled_Geo_HNI_FCS_input, file = "/Scaled Geo HNI.imp")

Scaled_Geo_HNT_FCS_input <- '
DATA: //Path/To//GM RSI Scaled.csv;
FIXED:
Age_Months
Child_Gender;
Parent_Ed_Cont;
Race;
Ethnicity;
ORDINAL: 
Geometric_Strategy;
Parent_Ed_Cont; 
NOMINAL:
Child_Gender;
FCS: Age_Months Parent_Ed_Cont Child_Gender Geometric_Strategy Mean_FD LA_HNT RA_HNT LP_HNT RP_HNT Left_RSC_HNT Right_RSC_HNT Left_PHG_HNT Right_PHG_HNT;
MISSING: NA;
SEED: 123456;
BURN: 75000;
ITERATIONS: 100000;
OPTIONS: labels;
NIMPS: 100;
SAVE: stacked = /Path/To/Scaled Geo HNT Data*.csv;
'

blimp(Scaled_Geo_HNT_FCS_input, file = "Path/To/Scaled Geo HNT.imp")

Scaled_Geo_RND_FCS_input <- '
DATA: //Path/To/GM RSI Scaled.csv;
FIXED:
Age_Months
Child_Gender;
Parent_Ed_Cont;
Race;
Ethnicity;
ORDINAL: 
Geometric_Strategy;
Parent_Ed_Cont; 
NOMINAL:
Child_Gender;
FCS: Age_Months Parent_Ed_Cont Child_Gender Geometric_Strategy Mean_FD LA_RND RA_RND LP_RND RP_RND Left_RSC_RND Right_RSC_RND Left_PHG_RND Right_PHG_RND;
MISSING: NA;
SEED: 123456;
BURN: 75000;
ITERATIONS: 100000;
OPTIONS: labels;
NIMPS: 100;
SAVE: stacked = /Path/To/Scaled Geo RND Data*.csv;
'

blimp(Scaled_Geo_RND_FCS_input, file = "Path/To/Scaled Geo RND.imp")

Scaled_Geo_RNI_FCS_input <- '
DATA: //Path/To/GM RSI Scaled.csv;
FIXED:
Age_Months
Child_Gender;
Parent_Ed_Cont;
Race;
Ethnicity;
ORDINAL: 
Geometric_Strategy;
Parent_Ed_Cont; 
NOMINAL:
Child_Gender;
FCS: Age_Months Parent_Ed_Cont Child_Gender Geometric_Strategy Mean_FD LA_RNI RA_RNI LP_RNI RP_RNI Left_RSC_RNI Right_RSC_RNI Left_PHG_RNI Right_PHG_RNI;
MISSING: NA;
SEED: 123456;
BURN: 75000;
ITERATIONS: 100000;
OPTIONS: labels;
NIMPS: 100;
SAVE: stacked = /Path/To/Scaled Geo RNI Data*.csv;
'

blimp(Scaled_Geo_RNI_FCS_input, file = "/Path/To/Scaled Geo RNI.imp")

Scaled_Geo_RNT_FCS_input <- '
DATA: //Path/To/GM RSI Scaled.csv;
FIXED:
Age_Months
Child_Gender;
Parent_Ed_Cont;
Race;
Ethnicity;
ORDINAL: 
Geometric_Strategy;
Parent_Ed_Cont; 
NOMINAL:
Child_Gender;
FCS: Age_Months Parent_Ed_Cont Child_Gender Geometric_Strategy Mean_FD LA_RNT RA_RNT LP_RNT RP_RNT Left_RSC_RNT Right_RSC_RNT Left_PHG_RNT Right_PHG_RNT;
MISSING: NA;
SEED: 123456;
BURN: 75000;
ITERATIONS: 100000;
OPTIONS: labels;
NIMPS: 100;
SAVE: stacked = /Path/To/Scaled Geo RNT Data*.csv;
'

blimp(Scaled_Geo_RNT_FCS_input, file = "Path/To/Scaled Geo RNT.imp")


Scaled_Landmark_HNI_FCS_input <- '
DATA: //Path/To/GM RSI Scaled.csv;
FIXED:
Age_Months
Child_Gender;
Parent_Ed_Cont;
Race;
Ethnicity;
ORDINAL: 
Featural_Strategy;
Parent_Ed_Cont; 
NOMINAL:
Child_Gender;
FCS: Age_Months Parent_Ed_Cont Child_Gender Featural_Strategy Mean_FD LA_HNI RA_HNI LP_HNI RP_HNI Left_RSC_HNI Right_RSC_HNI Left_PHG_HNI Right_PHG_HNI;
MISSING: NA;
SEED: 123456;
BURN: 75000;
ITERATIONS: 100000;
OPTIONS: labels;
NIMPS: 100;
SAVE: stacked = /Path/To/Scaled Landmark HNI Data*.csv;
'

blimp(Scaled_Landmark_HNI_FCS_input, file = "Path/To/Scaled Landmark HNI.imp")

Scaled_Landmark_HNT_FCS_input <- '
DATA: //Path/To/GM RSI Scaled.csv;
FIXED:
Age_Months
Child_Gender;
Parent_Ed_Cont;
Race;
Ethnicity;
ORDINAL: 
Featural_Strategy;
Parent_Ed_Cont; 
NOMINAL:
Child_Gender;
FCS: Age_Months Parent_Ed_Cont Child_Gender Featural_Strategy Mean_FD LA_HNT RA_HNT LP_HNT RP_HNT Left_RSC_HNT Right_RSC_HNT Left_PHG_HNT Right_PHG_HNT;
MISSING: NA;
SEED: 123456;
BURN: 75000;
ITERATIONS: 100000;
OPTIONS: labels;
NIMPS: 100;
SAVE: stacked = /Path/To/Scaled Landmark HNT Data*.csv;
'

blimp(Scaled_Landmark_HNT_FCS_input, file = "/Path/To/Scaled Landmark HNT.imp")

Scaled_Landmark_RND_FCS_input <- '
DATA: //Path/To/GM RSI Scaled.csv;
FIXED:
Age_Months
Child_Gender;
Parent_Ed_Cont;
Race;
Ethnicity;
ORDINAL: 
Featural_Strategy;
Parent_Ed_Cont; 
NOMINAL:
Child_Gender;
FCS: Age_Months Parent_Ed_Cont Child_Gender Featural_Strategy Mean_FD LA_RND RA_RND LP_RND RP_RND Left_RSC_RND Right_RSC_RND Left_PHG_RND Right_PHG_RND;
MISSING: NA;
SEED: 123456;
BURN: 75000;
ITERATIONS: 100000;
OPTIONS: labels;
NIMPS: 100;
SAVE: stacked = /Path/To/Scaled Landmark RND Data*.csv;
'

blimp(Scaled_Landmark_RND_FCS_input, file = "/Path/To/Scaled Landmark RND.imp")

Scaled_Landmark_RNI_FCS_input <- '
DATA: //Path/To/GM RSI Scaled.csv;
FIXED:
Age_Months
Child_Gender;
Parent_Ed_Cont;
Race;
Ethnicity;
ORDINAL: 
Featural_Strategy;
Parent_Ed_Cont; 
NOMINAL:
Child_Gender;
FCS: Age_Months Parent_Ed_Cont Child_Gender Featural_Strategy Mean_FD LA_RNI RA_RNI LP_RNI RP_RNI Left_RSC_RNI Right_RSC_RNI Left_PHG_RNI Right_PHG_RNI;
MISSING: NA;
SEED: 123456;
BURN: 75000;
ITERATIONS: 100000;
OPTIONS: labels;
NIMPS: 100;
SAVE: stacked = /Path/To/Scaled Landmark RNI Data*.csv;
'

blimp(Scaled_Landmark_RNI_FCS_input, file = "Path/To/Scaled Landmark RNI.imp")

Scaled_Landmark_RNT_FCS_input <- '
DATA: //Path/To/GM RSI Scaled.csv;
FIXED:
Age_Months
Child_Gender;
Parent_Ed_Cont;
Race;
Ethnicity;
ORDINAL: 
Featural_Strategy;
Parent_Ed_Cont; 
NOMINAL:
Child_Gender;
FCS: Age_Months Parent_Ed_Cont Child_Gender Featural_Strategy Mean_FD LA_RNT RA_RNT LP_RNT RP_RNT Left_RSC_RNT Right_RSC_RNT Left_PHG_RNT Right_PHG_RNT;
MISSING: NA;
SEED: 123456;
BURN: 75000;
ITERATIONS: 100000;
OPTIONS: labels;
NIMPS: 100;
SAVE: stacked = Path/To/Scaled Landmark RNT Data*.csv;
'

blimp(Scaled_Landmark_RNT_FCS_input, file = "/Path/To/Scaled Landmark RNT.imp")







