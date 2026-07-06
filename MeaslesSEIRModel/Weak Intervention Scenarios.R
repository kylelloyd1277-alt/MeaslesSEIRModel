#Parameter Settings

pars <- list(
  c = 0.3, #time before rash where individual is infectious
  v = 0.001, #supplementary vaccinations
  qe = 0.02, #quarantine of exposed
  qpep = 0.284, #post-exposure prophylaxis
  qi = 0.16 #quarantine of infectious
)

#Scenario 6

WeakIP70 <- measles.sim(
  vax.rate = 0.70, #vaccination rate
  pop.size = 100000, #population size
  I0 = 1, #number of infectious at the start
  pars = pars, #previously listed parameters
  nsims = 100 #number of simulations
)

sim_results6 <- WeakIP70 %>% #Run model
  group_by(simnum) %>%
  summarise(total_cases = sum(inci))

sim_results6 %>% #Collecting data from model
  summarise(
    mean = mean(total_cases, na.rm = TRUE),
    median = median(total_cases, na.rm = TRUE),
    min = min(total_cases, na.rm = TRUE),
    max = max(total_cases, na.rm = TRUE),
    proportion_zeros = mean(total_cases == 0)
  )

ggplot(sim_results6, aes(x = total_cases)) + #Graph
  geom_histogram(binwidth = 500, fill = "steelblue", color = "black") +
  geom_vline(xintercept = 14968, color = "red", linetype = "dashed", linewidth = 1.2) +
  labs(
    title = "Distribution of Total Measles Cases (70% Vaccination, Weak Intervention)",
    x = "Secondary Cases",
    y = "Number of Simulations"
  ) +
  theme_minimal()

write.csv(sim_results6, "sim_results6.csv", row.names = FALSE) #Saves model data

#Scenario 7

WeakIP75 <- measles.sim(
  vax.rate = 0.75, #vaccination rate
  pop.size = 100000, #population size
  I0 = 1, #number of infectious at the start
  pars = pars, #previously listed parameters
  nsims = 100 #number of simulations
)

sim_results7 <- WeakIP75 %>% #Run model
  group_by(simnum) %>%
  summarise(total_cases = sum(inci))

sim_results7 %>% #Collecting data from model
  summarise(
    mean = mean(total_cases, na.rm = TRUE),
    median = median(total_cases, na.rm = TRUE),
    min = min(total_cases, na.rm = TRUE),
    max = max(total_cases, na.rm = TRUE),
    proportion_zeros = mean(total_cases == 0)
  )

ggplot(sim_results7, aes(x = total_cases)) + #Graph
  geom_histogram(binwidth = 500, fill = "steelblue", color = "black") +
  geom_vline(xintercept = 10479.5, color = "red", linetype = "dashed", linewidth = 1.2) +
  labs(
    title = "Distribution of Total Measles Cases (75% Vaccination, Weak Intervention)",
    x = "Secondary Cases",
    y = "Number of Simulations"
  ) +
  theme_minimal()

write.csv(sim_results7, "sim_results7.csv", row.names = FALSE) #Saves model data

#Scenario 8

WeakIP80 <- measles.sim(
  vax.rate = 0.80, #vaccination rate
  pop.size = 100000, #population size
  I0 = 1, #number of infectious at the start
  pars = pars, #previously listed parameters
  nsims = 100 #number of simulations
)

sim_results8 <- WeakIP80 %>% #Run model
  group_by(simnum) %>%
  summarise(total_cases = sum(inci))

sim_results8 %>% #Collecting data from model
  summarise(
    mean = mean(total_cases, na.rm = TRUE),
    median = median(total_cases, na.rm = TRUE),
    min = min(total_cases, na.rm = TRUE),
    max = max(total_cases, na.rm = TRUE),
    proportion_zeros = mean(total_cases == 0)
  )

ggplot(sim_results8, aes(x = total_cases)) + #Graph
  geom_histogram(binwidth = 500, fill = "steelblue", color = "black") +
  geom_vline(xintercept = 5947.5, color = "red", linetype = "dashed", linewidth = 1.2) +
  labs(
    title = "Distribution of Total Measles Cases (80% Vaccination, Weak Intervention)",
    x = "Secondary Cases",
    y = "Number of Simulations"
  ) +
  theme_minimal()

write.csv(sim_results8, "sim_results8.csv", row.names = FALSE) #Saves model data

#Scenario 9

WeakIP85 <- measles.sim(
  vax.rate = 0.85, #vaccination rate
  pop.size = 100000, #population size
  I0 = 1, #number of infectious at the start
  pars = pars, #previously listed parameters
  nsims = 100 #number of simulations
)

sim_results9 <- WeakIP85 %>% #Run model
  group_by(simnum) %>%
  summarise(total_cases = sum(inci))

sim_results9 %>% #Collecting data from model
  summarise(
    mean = mean(total_cases, na.rm = TRUE),
    median = median(total_cases, na.rm = TRUE),
    min = min(total_cases, na.rm = TRUE),
    max = max(total_cases, na.rm = TRUE),
    proportion_zeros = mean(total_cases == 0)
  )

ggplot(sim_results9, aes(x = total_cases)) + #Graph
  geom_histogram(binwidth = 100, fill = "steelblue", color = "black") +
  geom_vline(xintercept = 2, color = "red", linetype = "dashed", linewidth = 1.2) +
  labs(
    title = "Distribution of Total Measles Cases (85% Vaccination, Weak Intervention)",
    x = "Secondary Cases",
    y = "Number of Simulations"
  ) +
  theme_minimal()

write.csv(sim_results9, "sim_results9.csv", row.names = FALSE) #Saves model data

#Scenario 10

WeakIP90 <- measles.sim(
  vax.rate = 0.90, #vaccination rate
  pop.size = 100000, #population size
  I0 = 1, #number of infectious at the start
  pars = pars, #previously listed parameters
  nsims = 100 #number of simulations
)

sim_results10 <- WeakIP90 %>% #Run model
  group_by(simnum) %>%
  summarise(total_cases = sum(inci))

sim_results10 %>% #Collecting data from model
  summarise(
    mean = mean(total_cases, na.rm = TRUE),
    median = median(total_cases, na.rm = TRUE),
    min = min(total_cases, na.rm = TRUE),
    max = max(total_cases, na.rm = TRUE),
    proportion_zeros = mean(total_cases == 0)
  )

ggplot(sim_results10, aes(x = total_cases)) + #Graph
  geom_histogram(binwidth = 10, fill = "steelblue", color = "black") +
  geom_vline(xintercept = 1, color = "red", linetype = "dashed", linewidth = 1.2) +
  labs(
    title = "Distribution of Total Measles Cases (90% Vaccination, Weak Intervention)",
    x = "Secondary Cases",
    y = "Number of Simulations"
  ) +
  theme_minimal()

write.csv(sim_results10, "sim_results10.csv", row.names = FALSE) #Saves model data