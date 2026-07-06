#Parameter Settings 16 (Weak v)

pars <- list(
  c = 0.3, #time before rash where individual is infectious
  v = 0.001, #supplementary vaccinations
  qe = 0.04, #quarantine of exposed
  qpep = 0.342, #post-exposure prophylaxis
  qi = 0.28 #quarantine of infectious
)

#Scenario 16

Weakv80 <- measles.sim(
  vax.rate = 0.80, #vaccination rate
  pop.size = 100000, #population size
  I0 = 1, #number of infectious at the start
  pars = pars, #previously listed parameters
  nsims = 100 #number of simulations
)

sim_results16 <- Weakv80 %>% #Run model
  group_by(simnum) %>%
  summarise(total_cases = sum(inci))

sim_results16 %>% #Collecting data from model
  summarise(
    mean = mean(total_cases, na.rm = TRUE),
    median = median(total_cases, na.rm = TRUE),
    min = min(total_cases, na.rm = TRUE),
    max = max(total_cases, na.rm = TRUE),
    proportion_zeros = mean(total_cases == 0)
  )

ggplot(sim_results16, aes(x = total_cases)) + #Graph
  geom_histogram(binwidth = 50, fill = "steelblue", color = "black") +
  geom_vline(xintercept = 4, color = "red", linetype = "dashed", linewidth = 1.2) +
  labs(
    title = "Distribution of Total Measles Cases (80% Vaccination, Weak v)",
    x = "Secondary Cases",
    y = "Number of Simulations"
  ) +
  theme_minimal()

write.csv(sim_results16, "sim_results16.csv", row.names = FALSE) #Saves model data

#Parameter Settings 17 (Weak qe)

pars <- list(
  c = 0.3, #time before rash where individual is infectious
  v = 0.003, #supplementary vaccinations
  qe = 0.02, #quarantine of exposed
  qpep = 0.342, #post-exposure prophylaxis
  qi = 0.28 #quarantine of infectious
)

#Scenario 17

Weakqe80 <- measles.sim(
  vax.rate = 0.80, #vaccination rate
  pop.size = 100000, #population size
  I0 = 1, #number of infectious at the start
  pars = pars, #previously listed parameters
  nsims = 100 #number of simulations
)

sim_results17 <- Weakqe80 %>% #Run model
  group_by(simnum) %>%
  summarise(total_cases = sum(inci))

sim_results17 %>% #Collecting data from model
  summarise(
    mean = mean(total_cases, na.rm = TRUE),
    median = median(total_cases, na.rm = TRUE),
    min = min(total_cases, na.rm = TRUE),
    max = max(total_cases, na.rm = TRUE),
    proportion_zeros = mean(total_cases == 0)
  )

ggplot(sim_results17, aes(x = total_cases)) + #Graph
  geom_histogram(binwidth = 100, fill = "steelblue", color = "black") +
  geom_vline(xintercept = 11, color = "red", linetype = "dashed", linewidth = 1.2) +
  labs(
    title = "Distribution of Total Measles Cases (80% Vaccination, Weak qe)",
    x = "Secondary Cases",
    y = "Number of Simulations"
  ) +
  theme_minimal()

write.csv(sim_results17, "sim_results17.csv", row.names = FALSE) #Saves model data

#Parameter Settings 18 (Weak qpep)

pars <- list(
  c = 0.3, #time before rash where individual is infectious
  v = 0.003, #supplementary vaccinations
  qe = 0.04, #quarantine of exposed
  qpep = 0.284, #post-exposure prophylaxis
  qi = 0.28 #quarantine of infectious
)

#Scenario 18

Weakqpep80 <- measles.sim(
  vax.rate = 0.80, #vaccination rate
  pop.size = 100000, #population size
  I0 = 1, #number of infectious at the start
  pars = pars, #previously listed parameters
  nsims = 100 #number of simulations
)

sim_results18 <- Weakqpep80 %>% #Run model
  group_by(simnum) %>%
  summarise(total_cases = sum(inci))

sim_results18 %>% #Collecting data from model
  summarise(
    mean = mean(total_cases, na.rm = TRUE),
    median = median(total_cases, na.rm = TRUE),
    min = min(total_cases, na.rm = TRUE),
    max = max(total_cases, na.rm = TRUE),
    proportion_zeros = mean(total_cases == 0)
  )

ggplot(sim_results18, aes(x = total_cases)) + #Graph
  geom_histogram(binwidth = 100, fill = "steelblue", color = "black") +
  geom_vline(xintercept = 8.5, color = "red", linetype = "dashed", linewidth = 1.2) +
  labs(
    title = "Distribution of Total Measles Cases (80% Vaccination, Weak qpep)",
    x = "Secondary Cases",
    y = "Number of Simulations"
  ) +
  theme_minimal()

write.csv(sim_results18, "sim_results18.csv", row.names = FALSE) #Saves model data

#Parameter Settings 19 (Weak qi)

pars <- list(
  c = 0.3, #time before rash where individual is infectious
  v = 0.003, #supplementary vaccinations
  qe = 0.04, #quarantine of exposed
  qpep = 0.342, #post-exposure prophylaxis
  qi = 0.16 #quarantine of infectious
)

#Scenario 19

Weakqi80 <- measles.sim(
  vax.rate = 0.80, #vaccination rate
  pop.size = 100000, #population size
  I0 = 1, #number of infectious at the start
  pars = pars, #previously listed parameters
  nsims = 100 #number of simulations
)

sim_results19 <- Weakqi80 %>% #Run model
  group_by(simnum) %>%
  summarise(total_cases = sum(inci))

sim_results19 %>% #Collecting data from model
  summarise(
    mean = mean(total_cases, na.rm = TRUE),
    median = median(total_cases, na.rm = TRUE),
    min = min(total_cases, na.rm = TRUE),
    max = max(total_cases, na.rm = TRUE),
    proportion_zeros = mean(total_cases == 0)
  )

ggplot(sim_results19, aes(x = total_cases)) + #Graph
  geom_histogram(binwidth = 50, fill = "steelblue", color = "black") +
  geom_vline(xintercept = 7.5, color = "red", linetype = "dashed", linewidth = 1.2) +
  labs(
    title = "Distribution of Total Measles Cases (80% Vaccination, Weak qi)",
    x = "Secondary Cases",
    y = "Number of Simulations"
  ) +
  theme_minimal()

write.csv(sim_results19, "sim_results19.csv", row.names = FALSE) #Saves model data

#Parameter Settings 20 (Strong v)

pars <- list(
  c = 0.3, #time before rash where individual is infectious
  v = 0.005, #supplementary vaccinations
  qe = 0.04, #quarantine of exposed
  qpep = 0.342, #post-exposure prophylaxis
  qi = 0.28 #quarantine of infectious
)

#Scenario 20

Strongv80 <- measles.sim(
  vax.rate = 0.80, #vaccination rate
  pop.size = 100000, #population size
  I0 = 1, #number of infectious at the start
  pars = pars, #previously listed parameters
  nsims = 100 #number of simulations
)

sim_results20 <- Strongv80 %>% #Run model
  group_by(simnum) %>%
  summarise(total_cases = sum(inci))

sim_results20 %>% #Collecting data from model
  summarise(
    mean = mean(total_cases, na.rm = TRUE),
    median = median(total_cases, na.rm = TRUE),
    min = min(total_cases, na.rm = TRUE),
    max = max(total_cases, na.rm = TRUE),
    proportion_zeros = mean(total_cases == 0)
  )

ggplot(sim_results20, aes(x = total_cases)) + #Graph
  geom_histogram(binwidth = 20, fill = "steelblue", color = "black") +
  geom_vline(xintercept = 2, color = "red", linetype = "dashed", linewidth = 1.2) +
  labs(
    title = "Distribution of Total Measles Cases (80% Vaccination, Strong v)",
    x = "Secondary Cases",
    y = "Number of Simulations"
  ) +
  theme_minimal()

write.csv(sim_results20, "sim_results20.csv", row.names = FALSE) #Saves model data

#Parameter Settings 21 (Strong qe)

pars <- list(
  c = 0.3, #time before rash where individual is infectious
  v = 0.003, #supplementary vaccinations
  qe = 0.06, #quarantine of exposed
  qpep = 0.342, #post-exposure prophylaxis
  qi = 0.28 #quarantine of infectious
)

#Scenario 21

Strongqe80 <- measles.sim(
  vax.rate = 0.80, #vaccination rate
  pop.size = 100000, #population size
  I0 = 1, #number of infectious at the start
  pars = pars, #previously listed parameters
  nsims = 100 #number of simulations
)

sim_results21 <- Strongqe80 %>% #Run model
  group_by(simnum) %>%
  summarise(total_cases = sum(inci))

sim_results21 %>% #Collecting data from model
  summarise(
    mean = mean(total_cases, na.rm = TRUE),
    median = median(total_cases, na.rm = TRUE),
    min = min(total_cases, na.rm = TRUE),
    max = max(total_cases, na.rm = TRUE),
    proportion_zeros = mean(total_cases == 0)
  )

ggplot(sim_results21, aes(x = total_cases)) + #Graph
  geom_histogram(binwidth = 15, fill = "steelblue", color = "black") +
  geom_vline(xintercept = 2, color = "red", linetype = "dashed", linewidth = 1.2) +
  labs(
    title = "Distribution of Total Measles Cases (80% Vaccination, Strong v)",
    x = "Secondary Cases",
    y = "Number of Simulations"
  ) +
  theme_minimal()

write.csv(sim_results21, "sim_results21.csv", row.names = FALSE) #Saves model data

#Parameter Settings 22 (Strong qpep)

pars <- list(
  c = 0.3, #time before rash where individual is infectious
  v = 0.003, #supplementary vaccinations
  qe = 0.04, #quarantine of exposed
  qpep = 0.40, #post-exposure prophylaxis
  qi = 0.28 #quarantine of infectious
)

#Scenario 22

Strongqpep80 <- measles.sim(
  vax.rate = 0.80, #vaccination rate
  pop.size = 100000, #population size
  I0 = 1, #number of infectious at the start
  pars = pars, #previously listed parameters
  nsims = 100 #number of simulations
)

sim_results22 <- Strongqpep80 %>% #Run model
  group_by(simnum) %>%
  summarise(total_cases = sum(inci))

sim_results22 %>% #Collecting data from model
  summarise(
    mean = mean(total_cases, na.rm = TRUE),
    median = median(total_cases, na.rm = TRUE),
    min = min(total_cases, na.rm = TRUE),
    max = max(total_cases, na.rm = TRUE),
    proportion_zeros = mean(total_cases == 0)
  )

ggplot(sim_results22, aes(x = total_cases)) + #Graph
  geom_histogram(binwidth = 20, fill = "steelblue", color = "black") +
  geom_vline(xintercept = 5.5, color = "red", linetype = "dashed", linewidth = 1.2) +
  labs(
    title = "Distribution of Total Measles Cases (80% Vaccination, Strong qpep)",
    x = "Secondary Cases",
    y = "Number of Simulations"
  ) +
  theme_minimal()

write.csv(sim_results22, "sim_results22.csv", row.names = FALSE) #Saves model data

#Parameter Settings 23 (Strong qi)

pars <- list(
  c = 0.3, #time before rash where individual is infectious
  v = 0.005, #supplementary vaccinations
  qe = 0.04, #quarantine of exposed
  qpep = 0.342, #post-exposure prophylaxis
  qi = 0.28 #quarantine of infectious
)

#Scenario 23

Strongqi80 <- measles.sim(
  vax.rate = 0.80, #vaccination rate
  pop.size = 100000, #population size
  I0 = 1, #number of infectious at the start
  pars = pars, #previously listed parameters
  nsims = 100 #number of simulations
)

sim_results23 <- Strongqi80 %>% #Run model
  group_by(simnum) %>%
  summarise(total_cases = sum(inci))

sim_results23 %>% #Collecting data from model
  summarise(
    mean = mean(total_cases, na.rm = TRUE),
    median = median(total_cases, na.rm = TRUE),
    min = min(total_cases, na.rm = TRUE),
    max = max(total_cases, na.rm = TRUE),
    proportion_zeros = mean(total_cases == 0)
  )

ggplot(sim_results23, aes(x = total_cases)) + #Graph
  geom_histogram(binwidth = 20, fill = "steelblue", color = "black") +
  geom_vline(xintercept = 12, color = "red", linetype = "dashed", linewidth = 1.2) +
  labs(
    title = "Distribution of Total Measles Cases (80% Vaccination, Strong qi)",
    x = "Secondary Cases",
    y = "Number of Simulations"
  ) +
  theme_minimal()

write.csv(sim_results23, "sim_results23.csv", row.names = FALSE) #Saves model data