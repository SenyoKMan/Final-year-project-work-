library(dplyr)
library(lubridate)

data <- read.csv("C:/Users/senyo/Desktop/FInal year project/Northern_Ghana_clean.csv")

data$date <- as.Date(data$date)

planting_season <- data %>%
  filter(month(date) >= 5 & month(date) <= 9)

annual_total <- planting_season %>%
  group_by(Year = year(date), PCODE) %>%
  summarise(Total_rainfall = sum(rfh, na.rm = TRUE),
            .groups = "drop")

plot(data$rfh)

gh04_data <- data %>%
  filter(PCODE == "GH04")

plot(gh04_data$rfh)

#######################################################################################################

rain_trigger <- 600       #Rainfall trigger 
exit_thres <- 1000         #Exit threshold 
max_payout <- 8100          #Maximum insured payout 


# Calculate insurance payout
annual_total <- annual_total %>%
  mutate(
    payout = case_when(
      Total_rainfall <= rain_trigger ~ max_payout,
      
      Total_rainfall > rain_trigger &
        Total_rainfall < exit_thres ~
        max_payout * (exit_thres - Total_rainfall) /
        (exit_thres - rain_trigger),
      
      Total_rainfall >= exit_thres ~ 0
    )
  )
