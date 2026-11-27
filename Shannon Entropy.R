library(dplyr)

data <- read.csv("C:/Users/senyo/Desktop/FInal year project/Northern_Ghana_clean.csv")

data <- data %>%
  mutate(state_label = ifelse(rfh<10, "dry","wet"))

#Shannon Entropy formula 
calc_entropy <- function(probs){
  probs <- probs[probs>0]
  -sum(probs*log2(probs))
}

#------------------------------------------------------------------------------------------------------
# Static State Entropy 
#------------------------------------------------------------------------------------------------------

static_entropy <- data %>% 
  group_by(PCODE) %>%
  summarize(
    p_dry = mean(state_label == "dry"),
    p_wet = mean(state_label == "wet"),
    H_static = calc_entropy(c(p_dry,p_wet)),
    .groups = "drop"
  )

print(static_entropy)

# Interpretation of Static State Entropy H(S) [0 = predictable, 1 = 50/50 coin flip]
# Baseline unpredictability of a random dekad, ignoring previous weather (memoryless):
# - GH04 (0.870 bits): Highest uncertainty; dry/wet split (29.1% vs 70.9%) is closest to 50/50.
# - GH14 (0.811 bits): Moderate-high uncertainty; 1 in 4 dekads is dry (25.0%).
# - GH15 (0.629 bits): Lowest uncertainty; heavily wet-dominated (84.2%), easiest to guess.


#------------------------------------------------------------------------------------------------------
# Conditional Entropy and Markov entropy rate 
#------------------------------------------------------------------------------------------------------

markov_entropy <- data %>%
  group_by(PCODE) %>%
  mutate(prev_state = lag(state_label,1)) %>%
  filter(!is.na(prev_state)) %>%
  group_by(PCODE, prev_state) %>%
  summarise(
    n_state = n(),
    p_to_dry = mean(state_label == "dry"),
    p_to_wet = mean(state_label == "wet"),
    H_cond = calc_entropy(c(p_to_dry,p_to_wet)),
    .groups = "drop"
  ) %>%
  group_by(PCODE) %>%
  summarise(
    H_given_dry = H_cond[prev_state == "dry"],
    H_given_wet = H_cond[prev_state == "wet"],
    H_rate = sum((n_state/ sum(n_state))*H_cond),
    .groups = "drop"
  )

print(markov_entropy)

# Interpretation of Markov Entropy Rate [Uncertainty remaining AFTER knowing yesterday's weather]
# Comparing H_rate to H_static quantifies the exact uncertainty removed by weather memory:
# - GH04 (H_rate = 0.517, down from 0.870) & GH14 (0.478, down from 0.811):
#   Strong weather memory cuts uncertainty by ~41%. Moderate H_given_dry (~0.75-0.77) shows droughts lock in and persist.
# - GH15 (H_rate = 0.514, down from 0.629):
#   H_given_dry = 0.996 bits (~1.0 max) reveals a literal 50/50 coin-flip drought regime once dry;
#   overall uncertainty still drops mainly because wet spells persist (H_given_wet = 0.424).



#------------------------------------------------------------------------------------------------------
#Dry Spell Duration Entropy 
#------------------------------------------------------------------------------------------------------

#Measuring the length of every dry spell 
dry_spell_lengths <- data %>%
  group_by(PCODE) %>%
  mutate(
    spell_id = cumsum(state_label != lag(state_label, default = first(state_label))) 
  ) %>%
  filter(state_label == "dry") %>%
  group_by(PCODE, spell_id) %>%
  summarise(spell_length = n(), .groups = "drop")

#Shannon Entropy for the dry spell
duration_entropy <- dry_spell_lengths %>%
  group_by(PCODE, spell_length) %>%
  summarise(freq = n(), .groups = "drop") %>%
  group_by(PCODE) %>%
  summarise(
    H_dry_duration = calc_entropy(freq/sum(freq)),
    .groups = "drop"
  )

print(duration_entropy)

# Interpretation of Dry Spell Duration Entropy H(L_dry) [Not capped at 1 bit; many possible lengths]
# Measures how unpredictable a drought's total length is once it begins:
# - GH04 (2.98 bits) & GH14 (3.00 bits): High duration entropy; drought lengths spread widely
#   across many dekads, signaling high tail risk for insurers.
# - GH15 (2.12 bits): Lower duration entropy; dry spells are shorter and more tightly clustered,
#   even though dekad-to-dekad transitions are chaotic.
# Key Takeaway: High duration uncertainty in GH04/GH14 justifies modeling explicit sojourn
# times with a Hidden Semi-Markov Model (HSMM) instead of a memoryless geometric HMM.