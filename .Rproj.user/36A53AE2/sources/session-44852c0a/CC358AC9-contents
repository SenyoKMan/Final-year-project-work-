#Libraries 
library(dplyr)
library(lubridate)

#Loading the CHIPS dataset 
data <- read.csv("C:/Users/senyo/Downloads/gha-rainfall-subnat-full.csv")

#Displaying first few lines 
head(data)

#PCodes for Northern Ghana 
northern_pcodes <- c()

pcode_count <- table(data$PCODE)
pcode_count

table(data$adm_level)

table(data$adm_id)

#Spliting the data into regional levels 
regional_level <- subset(data, data$adm_level ==1)
head(regional_level)

table(regional_level$PCODE)


#Selecting northern Ghana from data set 
Northern_Ghana <- subset(regional_level, PCODE %in%  c("GH04","GH14","GH15"))

table(Northern_Ghana$version)

#Selecting final recorded rainfall levels
Northern_Ghana_final <- subset(Northern_Ghana, Northern_Ghana$version == "final")
table(Northern_Ghana_final$version)

variable.names(Northern_Ghana_final)

Northern_Ghana_clean <- Northern_Ghana_final %>% select("date","PCODE","rfh")

rownames(Northern_Ghana_clean) <- NULL

write.csv(Northern_Ghana_clean, "Northern_Ghana_clean.csv", row.names = FALSE)
