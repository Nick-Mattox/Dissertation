" 
T1 Sequence 0: no scan
T1 Sequence 1: T1 -> T2 
T1 Sequence 2: T1 -> PD
T1 Sequence 3: Nothing after T1, use runsheet time
T1 Sequence 4: Time for scan after T1 is messed up, use runsheet time

T1_Runsheet is the time the listed with the T1 ending 
End_Runsheet is the time the scan session ended from the runsheet
T2 start time is the T2_vNav sequence"

library(dplyr)
library(lubridate)
scan_dat <- read.csv("All Scan Times.csv")
# Only worried about T1 here.

scan_dat <- scan_dat %>%
  mutate(
    T1_Start = as.POSIXct(T1_Start, format = "%I:%M:%S %p"),
    T2_Start = as.POSIXct(T2_Start, format = "%I:%M:%S %p"),
    PD_Start = as.POSIXct(PD_Start, format = "%I:%M:%S %p"),
    End_Runsheet = as.POSIXct(End_Runsheet, format = "%I:%M:%S %p")
  )

# Subset by T1_Sequence and compute durations
seq0 <- scan_dat %>% filter(T1_Sequence == 0) %>%
  mutate(T1_Minutes = NA_real_, T1_Seconds = NA_real_)

seq1 <- scan_dat %>% filter(T1_Sequence == 1) %>%
  mutate(
    T1_Minutes = as.numeric(difftime(T2_Start, T1_Start, units = "mins")),
    T1_Seconds = as.numeric(difftime(T2_Start, T1_Start, units = "secs"))
  )

seq2 <- scan_dat %>% filter(T1_Sequence == 2) %>%
  mutate(
    T1_Minutes = as.numeric(difftime(PD_Start, T1_Start, units = "mins")),
    T1_Seconds = as.numeric(difftime(PD_Start, T1_Start, units = "secs"))
  )

seq3 <- scan_dat %>% filter(T1_Sequence == 3) %>%
  mutate(
    T1_Minutes = as.numeric(difftime(End_Runsheet, T1_Start, units = "mins")),
    T1_Seconds = as.numeric(difftime(End_Runsheet, T1_Start, units = "secs"))
  )

# Combine all subsets and restore original subject order
scan_dat_final <- bind_rows(seq0, seq1, seq2, seq3) %>%
  arrange(factor(Subject, levels = scan_dat$Subject))


write.csv(scan_dat_final, "T1 Durations.csv")