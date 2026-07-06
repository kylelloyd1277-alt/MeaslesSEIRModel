#Run these packages
install.packages("dplyr")
library(dplyr)

install.packages("ggplot2")
library(ggplot2)

#Base Scenario Parameters
pars <- list(
  c = 0.3, #time before rash where individual is infectious
  v = 0.003, #supplementary vaccinations
  qe = 0.04, #quarantine of exposed
  qpep = 0.342, #post-exposure prophylaxis
  qi = 0.28 #quarantine of infectious
)

#Scenario 1

BaseIP70 <- measles.sim(
  vax.rate = 0.70, #vaccination rate
  pop.size = 100000, #population size
  I0 = 1, #number of infectious at the start
  pars = pars, #previously listed parameters
  nsims = 100 #number of simulations
)

sim_results1 <- BaseIP70 %>% #Run model
  group_by(simnum) %>%
  summarise(total_cases = sum(inci))

sim_results1 %>% #Collecting data from model
  summarise(
    mean = mean(total_cases, na.rm = TRUE),
    median = median(total_cases, na.rm = TRUE),
    min = min(total_cases, na.rm = TRUE),
    max = max(total_cases, na.rm = TRUE),
    proportion_zeros = mean(total_cases == 0)
  )

ggplot(sim_results1, aes(x = total_cases)) + #Graph
  geom_histogram(binwidth = 250, fill = "steelblue", color = "black") +
  geom_vline(xintercept = 1984.5, color = "red", linetype = "dashed", linewidth = 1.2) +
  labs(
    title = "Distribution of Total Measles Cases (70% Vaccination, Base Intervention)",
    x = "Secondary Cases",
    y = "Number of Simulations"
  ) +
  theme_minimal()

write.csv(sim_results1, "sim_results1.csv", row.names = FALSE) #Saves model data

#Scenario 2

BaseIP75 <- measles.sim(
  vax.rate = 0.75, #vaccination rate
  pop.size = 100000, #population size
  I0 = 1, #number of infectious at the start
  pars = pars, #previously listed parameters
  nsims = 100 #number of simulations
)

sim_results2 <- BaseIP75 %>% #Run model
  group_by(simnum) %>%
  summarise(total_cases = sum(inci))

sim_results2 %>% #Collecting data from model
  summarise(
    mean = mean(total_cases, na.rm = TRUE),
    median = median(total_cases, na.rm = TRUE),
    min = min(total_cases, na.rm = TRUE),
    max = max(total_cases, na.rm = TRUE),
    proportion_zeros = mean(total_cases == 0)
  )

ggplot(sim_results2, aes(x = total_cases)) + #Graph
  geom_histogram(binwidth = 150, fill = "steelblue", color = "black") +
  geom_vline(xintercept = 4, color = "red", linetype = "dashed", linewidth = 1.2) +
  labs(
    title = "Distribution of Total Measles Cases (75% Vaccination, Base Intervention)",
    x = "Secondary Cases",
    y = "Number of Simulations"
  ) +
  theme_minimal()

write.csv(sim_results2, "sim_results2.csv", row.names = FALSE) #Saves model data

#Scenario 3 (Run scenario 1000 times)

BaseIP80 <- measles.sim(
  vax.rate = 0.80, #vaccination rate
  pop.size = 100000, #population size
  I0 = 1, #number of infectious at the start
  pars = pars, #previously listed parameters
  nsims = 1000 #number of simulations
)

sim_results3 <- BaseIP80 %>% #Run model
  group_by(simnum) %>%
  summarise(total_cases = sum(inci))

sim_results3 %>% #Collecting data from model
  summarise(
    mean = mean(total_cases, na.rm = TRUE),
    median = median(total_cases, na.rm = TRUE),
    min = min(total_cases, na.rm = TRUE),
    max = max(total_cases, na.rm = TRUE),
    proportion_zeros = mean(total_cases == 0)
  )

ggplot(sim_results3, aes(x = total_cases)) + #Graph
  geom_histogram(binwidth = 50, fill = "steelblue", color = "black") +
  geom_vline(xintercept = 4, color = "red", linetype = "dashed", linewidth = 1.2) +
  labs(
    title = "Distribution of Total Measles Cases (80% Vaccination, Base Intervention)",
    x = "Secondary Cases",
    y = "Number of Simulations"
  ) +
  theme_minimal()

write.csv(sim_results3, "sim_results3.csv", row.names = FALSE) #Saves model data

#Scenario 4

BaseIP85 <- measles.sim(
  vax.rate = 0.85, #vaccination rate
  pop.size = 100000, #population size
  I0 = 1, #number of infectious at the start
  pars = pars, #previously listed parameters
  nsims = 1000 #number of simulations
)

sim_results4 <- BaseIP85 %>% #Run model
  group_by(simnum) %>%
  summarise(total_cases = sum(inci))

sim_results4 %>% #Collecting data from model
  summarise(
    mean = mean(total_cases, na.rm = TRUE),
    median = median(total_cases, na.rm = TRUE),
    min = min(total_cases, na.rm = TRUE),
    max = max(total_cases, na.rm = TRUE),
    proportion_zeros = mean(total_cases == 0)
  )

ggplot(sim_results4, aes(x = total_cases)) + #Graph
  geom_histogram(binwidth = 3, fill = "steelblue", color = "black") +
  geom_vline(xintercept = 2, color = "red", linetype = "dashed", linewidth = 1.2) +
  labs(
    title = "Distribution of Total Measles Cases (85% Vaccination, Base Intervention)",
    x = "Secondary Cases",
    y = "Number of Simulations"
  ) +
  theme_minimal()

write.csv(sim_results4, "sim_results4.csv", row.names = FALSE) #Saves model data

#Scenario 5

BaseIP90 <- measles.sim(
  vax.rate = 0.90, #vaccination rate
  pop.size = 100000, #population size
  I0 = 1, #number of infectious at the start
  pars = pars, #previously listed parameters
  nsims = 1000 #number of simulations
)

sim_results5 <- BaseIP90 %>% #Run model
  group_by(simnum) %>%
  summarise(total_cases = sum(inci))

sim_results5 %>% #Collecting data from model
  summarise(
    mean = mean(total_cases, na.rm = TRUE),
    median = median(total_cases, na.rm = TRUE),
    min = min(total_cases, na.rm = TRUE),
    max = max(total_cases, na.rm = TRUE),
    proportion_zeros = mean(total_cases == 0)
  )

ggplot(sim_results5, aes(x = total_cases)) + #Graph
  geom_histogram(binwidth = 1, fill = "steelblue", color = "black") +
  geom_vline(xintercept = 1, color = "red", linetype = "dashed", linewidth = 1.2) +
  labs(
    title = "Distribution of Total Measles Cases (90% Vaccination, Base Intervention)",
    x = "Secondary Cases",
    y = "Number of Simulations"
  ) +
  theme_minimal()

write.csv(sim_results5, "sim_results5.csv", row.names = FALSE) #Saves model data