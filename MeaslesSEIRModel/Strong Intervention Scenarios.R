#Parameter Settings

pars <- list(
  c = 0.3, #time before rash where individual is infectious
  v = 0.005, #supplementary vaccinations
  qe = 0.06, #quarantine of exposed
  qpep = 0.40, #post-exposure prophylaxis
  qi = 0.40 #quarantine of infectious
)

#Scenario 11

StrongIP70 <- measles.sim(
  vax.rate = 0.70, #vaccination rate
  pop.size = 100000, #population size
  I0 = 1, #number of infectious at the start
  pars = pars, #previously listed parameters
  nsims = 100 #number of simulations
)

sim_results11 <- StrongIP70 %>% #Run model
  group_by(simnum) %>%
  summarise(total_cases = sum(inci))

sim_results11 %>% #Collecting data from model
  summarise(
    mean = mean(total_cases, na.rm = TRUE),
    median = median(total_cases, na.rm = TRUE),
    min = min(total_cases, na.rm = TRUE),
    max = max(total_cases, na.rm = TRUE),
    proportion_zeros = mean(total_cases == 0)
  )

ggplot(sim_results11, aes(x = total_cases)) + #Graph
  geom_histogram(binwidth = 50, fill = "steelblue", color = "black") +
  geom_vline(xintercept = 11, color = "red", linetype = "dashed", linewidth = 1.2) +
  labs(
    title = "Distribution of Total Measles Cases (70% Vaccination, Strong Intervention)",
    x = "Secondary Cases",
    y = "Number of Simulations"
  ) +
  theme_minimal()

write.csv(sim_results11, "sim_results11.csv", row.names = FALSE) #Saves model data

#Scenario 12

StrongIP75 <- measles.sim(
  vax.rate = 0.75, #vaccination rate
  pop.size = 100000, #population size
  I0 = 1, #number of infectious at the start
  pars = pars, #previously listed parameters
  nsims = 100 #number of simulations
)

sim_results12 <- StrongIP75 %>% #Run model
  group_by(simnum) %>%
  summarise(total_cases = sum(inci))

sim_results12 %>% #Collecting data from model
  summarise(
    mean = mean(total_cases, na.rm = TRUE),
    median = median(total_cases, na.rm = TRUE),
    min = min(total_cases, na.rm = TRUE),
    max = max(total_cases, na.rm = TRUE),
    proportion_zeros = mean(total_cases == 0)
  )

ggplot(sim_results12, aes(x = total_cases)) + #Graph
  geom_histogram(binwidth = 10, fill = "steelblue", color = "black") +
  geom_vline(xintercept = 1, color = "red", linetype = "dashed", linewidth = 1.2) +
  labs(
    title = "Distribution of Total Measles Cases (75% Vaccination, Strong Intervention)",
    x = "Secondary Cases",
    y = "Number of Simulations"
  ) +
  theme_minimal()

write.csv(sim_results12, "sim_results12.csv", row.names = FALSE) #Saves model data

#Scenario 13

StrongIP80 <- measles.sim(
  vax.rate = 0.80, #vaccination rate
  pop.size = 100000, #population size
  I0 = 1, #number of infectious at the start
  pars = pars, #previously listed parameters
  nsims = 100 #number of simulations
)

sim_results13 <- StrongIP80 %>% #Run model
  group_by(simnum) %>%
  summarise(total_cases = sum(inci))

sim_results13 %>% #Collecting data from model
  summarise(
    mean = mean(total_cases, na.rm = TRUE),
    median = median(total_cases, na.rm = TRUE),
    min = min(total_cases, na.rm = TRUE),
    max = max(total_cases, na.rm = TRUE),
    proportion_zeros = mean(total_cases == 0)
  )

ggplot(sim_results13, aes(x = total_cases)) + #Graph
  geom_histogram(binwidth = 5, fill = "steelblue", color = "black") +
  geom_vline(xintercept = 1, color = "red", linetype = "dashed", linewidth = 1.2) +
  labs(
    title = "Distribution of Total Measles Cases (80% Vaccination, Strong Intervention)",
    x = "Secondary Cases",
    y = "Number of Simulations"
  ) +
  theme_minimal()

write.csv(sim_results13, "sim_results13.csv", row.names = FALSE) #Saves model data

#Scenario 14

StrongIP85 <- measles.sim(
  vax.rate = 0.85, #vaccination rate
  pop.size = 100000, #population size
  I0 = 1, #number of infectious at the start
  pars = pars, #previously listed parameters
  nsims = 100 #number of simulations
)

sim_results14 <- StrongIP85 %>% #Run model
  group_by(simnum) %>%
  summarise(total_cases = sum(inci))

sim_results14 %>% #Collecting data from model
  summarise(
    mean = mean(total_cases, na.rm = TRUE),
    median = median(total_cases, na.rm = TRUE),
    min = min(total_cases, na.rm = TRUE),
    max = max(total_cases, na.rm = TRUE),
    proportion_zeros = mean(total_cases == 0)
  )

ggplot(sim_results14, aes(x = total_cases)) + #Graph
  geom_histogram(binwidth = 1, fill = "steelblue", color = "black") +
  geom_vline(xintercept = 1, color = "red", linetype = "dashed", linewidth = 1.2) +
  labs(
    title = "Distribution of Total Measles Cases (85% Vaccination, Strong Intervention)",
    x = "Secondary Cases",
    y = "Number of Simulations"
  ) +
  theme_minimal()

write.csv(sim_results14, "sim_results14.csv", row.names = FALSE) #Saves model data

#Scenario 15

StrongIP90 <- measles.sim(
  vax.rate = 0.90, #vaccination rate
  pop.size = 100000, #population size
  I0 = 1, #number of infectious at the start
  pars = pars, #previously listed parameters
  nsims = 100 #number of simulations
)

sim_results15 <- StrongIP90 %>% #Run model
  group_by(simnum) %>%
  summarise(total_cases = sum(inci))

sim_results15 %>% #Collecting data from model
  summarise(
    mean = mean(total_cases, na.rm = TRUE),
    median = median(total_cases, na.rm = TRUE),
    min = min(total_cases, na.rm = TRUE),
    max = max(total_cases, na.rm = TRUE),
    proportion_zeros = mean(total_cases == 0)
  )

ggplot(sim_results15, aes(x = total_cases)) + #Graph
  geom_histogram(binwidth = 1, fill = "steelblue", color = "black") +
  geom_vline(xintercept = 0, color = "red", linetype = "dashed", linewidth = 1.2) +
  labs(
    title = "Distribution of Total Measles Cases (90% Vaccination, Strong Intervention)",
    x = "Secondary Cases",
    y = "Number of Simulations"
  ) +
  theme_minimal()

write.csv(sim_results15, "sim_results15.csv", row.names = FALSE) #Saves model data