library(R.utils)
sourceDirectory('R/', modifiedOnly=FALSE)

agent_state_0 <- init_simulated_population(100)

agent_state_0$temp_suitability <- rep(NA, nrow(agent_state_0))
agent_state_0$oxygen_suitability <- rep(NA, nrow(agent_state_0))
agent_state_0$food_suitability <- rep(NA, nrow(agent_state_0))
agent_state_0$overall_suitability <- rep(NA, nrow(agent_state_0))

if (!exists("world_state", inherits = TRUE)) {
  world_state <- "~/Desktop/Manucripts/phanero_cgenie/muffin.CB.L23z_201_z32.BASES-1.config"
}

for(i in 1:nrow(agent_state_0)){
  
  agent_state <- agent_state_0[i,]
  agent_suitability <- read_environment(agent_state, "lat", "lng", world_state)
  
  agent_state_0$temp_suitability[i] <- agent_suitability$temp_suitability
  agent_state_0$oxygen_suitability[i] <- agent_suitability$oxygen_suitability
  agent_state_0$food_suitability[i] <- agent_suitability$food_suitability
  agent_state_0$overall_suitability[i] <- agent_suitability$overall_suitability
  
  
}

agent_state_0$persistence_probability <- calc_persistence(agent_state_0$overall_suitability)$p_persist

if(isTRUE(make_initial_map)){
  agent_map(agent_state_0, 201, 'midpoint_lng', 'midpoint_lat')
}

#save in list
agent_population_history <- list()
agent_population_history <- record_agent_population(agent_state_0, agent_population_history, 0)
