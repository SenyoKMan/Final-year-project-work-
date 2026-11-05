#Libraries
library(psych)
library(dplyr)

#Loading the data
df <- read.csv("C:/Users/senyo/Desktop/FInal year project/Northern_Ghana_clean.csv")
head(df)

#Descriptive Statistic
describeBy(df$rfh)


#Histogram of 10 day rainfall 
hist(df$rfh,
     main = "Distribution of 10-day Rainfall in Northern Ghana",
     xlab = "Rainfall (mm)",
     col = "skyblue",
     breaks = 30)

###### The 10-day rainfall averaged 37.27 mm across 4,923 observations in Northern Ghana, with a standard deviation of 30.21 mm , indicating substantial variability. Rainfall ranged from 0.9 to 212.4 mm. Positive skewness (1.01) suggests that a few high-rainfall observations raise the average above the median (32.68 mm), indicating an asymmetric distribution with occasional very wet periods.



#Descriptive Statistics for distinct regions 
describeBy(df$rfh, group = df$PCODE)

par(mfrow=c(3,1))

# Northern Region
hist(df$rfh[df$PCODE == "GH04"], 
     main = "Northern Region(GH04)",
     xlab = "10-Day Rainfall (mm)",
     ylab = "Frequency",
     col = "skyblue",
     border = "White")

# Upper East Region
hist(df$rfh[df$PCODE == "GH14"], 
     main = "Upper East Region(GH14)",
     xlab = "10-Day Rainfall (mm)",
     ylab = "Frequency",
     col = "lightgreen",
     border = "White")

# Upper West Region
hist(df$rfh[df$PCODE == "GH15"], 
     main = "Upper West Region(GH15)",
     xlab = "10-Day Rainfall (mm)",
     ylab = "Frequency",
     col = "salmon",
     border = "White")

#The descriptive statistics reveal regional differences in 10-day rainfall. Upper West (GH15) recorded the highest mean rainfall (43.12 mm) and greatest variability (SD = 34.17 mm), followed by Upper East (GH14; mean = 35.55 mm) and Northern Region (GH04; mean = 33.14 mm). Rainfall distributions were positively skewed across all three regions, particularly in Upper West, suggesting occasional high-rainfall periods. Overall, Upper West experienced higher and more variable 10-day rainfall during the study period.


# Shapiro-Wilk normality test for each group

# GH04
shapiro.test(df$rfh[df$PCODE == "GH04"])

# GH14
shapiro.test(df$rfh[df$PCODE == "GH14"])

# GH15
shapiro.test(df$rfh[df$PCODE == "GH15"])


#####################################################################################################

#Creating Dry and wet States based on a 10mm threshold 
df$state_label <- ifelse(df$rfh < 10,"dry", "wet" )

table(df$state_label)

Dry_count <- sum(df$state_label == "dry", na.rm=TRUE)

Wet_Count <- sum(df$state_label == "wet", na.rm = TRUE)

State_count <- length(df$state_label)

#Dry Percentage 
Dry_P <- (Dry_count/State_count)*100

#Wet Percentage 
Wet_P <- (Wet_Count/State_count)*100


#Creating a Spell column 
df$Spell <-  cumsum(
        c(TRUE, df$state_label[-1] != df$state_label[-nrow(df)])
)

#Summary of data
spell_lengths <- df %>%
        group_by(PCODE, Spell, state_label) %>%
        summarise(
                spell_length = n(),
                .groups = "drop"
        )

dry_spell_lengths <- df %>%
        filter(state_label == "dry") %>%
        group_by(PCODE, Spell, state_label) %>%
        summarise(
                spell_length = n(),
                .groups = "drop"
        )

dry_spell_metrics <- dry_spell_lengths %>%
        group_by(PCODE) %>%
        summarise(
                total_spells = n(),
                average_spell_length = mean(spell_length),
                maximum_spell_length = max(spell_length),
                .groups = "drop"
        )



####################################################################################################

transition_matrix <- df %>%
        # Group by region so the last day of GH04 doesn't bleed into the first day of GH14
        group_by(PCODE) %>%
        mutate(
                # Create a new column showing the state of the previous dekad
                prev_state = lag(state_label, n = 1)
        ) %>%
        # Remove the very first row for each PCODE because it has no 'previous' dekad
        filter(!is.na(prev_state)) %>%
        # Group by both the region and what the previous state was
        group_by(PCODE, prev_state) %>%
        summarise(
                total_transitions = n(),
                # Count occurrences of the current state
                count_to_dry = sum(state_label == "dry"),
                count_to_wet = sum(state_label == "wet"),
                # Calculate the empirical probabilities (as percentages)
                prob_to_dry = (count_to_dry / total_transitions) * 100,
                prob_to_wet = (count_to_wet / total_transitions) * 100,
                .groups = "drop"
        )

# View the final transition probabilities
print(transition_matrix)


####################################################################################################

# Chi-Square Test of Independence for each Region


# 1. Ensure the prev_state column exists (we created this in the transition step)
df <- df %>%
        group_by(PCODE) %>%
        mutate(prev_state = lag(state_label, 1)) %>%
        filter(!is.na(prev_state)) # Drop the first row of each group

# 2. Run the Chi-Square test for GH04
cat("\n--- Chi-Square Test for GH04 ---\n")
gh04_table <- table(df$prev_state[df$PCODE == "GH04"], df$state_label[df$PCODE == "GH04"])
print(gh04_table)
print(chisq.test(gh04_table, correct = FALSE))

# 3. Run the Chi-Square test for GH14
cat("\n--- Chi-Square Test for GH14 ---\n")
gh14_table <- table(df$prev_state[df$PCODE == "GH14"], df$state_label[df$PCODE == "GH14"])
print(gh14_table)
print(chisq.test(gh14_table, correct = FALSE))

# 4. Run the Chi-Square test for GH15
cat("\n--- Chi-Square Test for GH15 ---\n")
gh15_table <- table(df$prev_state[df$PCODE == "GH15"], df$state_label[df$PCODE == "GH15"])
print(gh15_table)
print(chisq.test(gh15_table, correct = FALSE))