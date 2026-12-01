#Model run on a static cGENIE reconstruction
#Example for workflow development

set.seed(541)

#=== Load packages and functions ===#
library(rgplates)
library(ggplot2)
library(palaeoverse)
library(PaleoClimR)
library(R.utils)
sourceDirectory('R/', modifiedOnly=FALSE)

#=== additional data input: cGENIE reconstruction file ===#
#This will change for you based on your environmental data input:
world_state <- "~/Desktop/Manucripts/phanero_cgenie/muffin.CB.L23z_201_z32.BASES-1.config"

#=== Step 1: Initialise agent population ===#
#This script never needs to change, so we can just run it at the start of every model
make_initial_map <- TRUE
#source('scripts/initialise_agent_population.R')
source('scripts/initialise_simulated_agent_population.R')

#Worth checking everything looks okay
#View(agent_population_history)
#View(agent_population_history$timestep_0)

#Remove any initialised agents whose suitability scores could not be generated due to fossil-climate model mismatch
agent_population_history$timestep_0 <- subset(agent_population_history$timestep_0, !is.na(overall_suitability))

print('Initial agent population created. Starting model run now.')

#=== Step 2: Run timesteps ===#
timesteps <- 50
for(t in 1:timesteps){
  
  agent_population_history <- update_agents(agents=agent_population_history[[t]],
                              timestep=t,
                              history_list=agent_population_history,
                              world_file=world_state,
                              carrying_capacity=500)
  paste('finished timestep: ', t)
  
}


folder_name <- format(Sys.time(), "%Y-%m-%d-%H:%M")
paste0('output/',folder_name,'/agent_map_t-',t,'.png')

for(t in 1:timesteps){
  
  agents <- agent_population_history[[t]]
  t_map <- agent_map(agents, 201, "midpoint_lng", "midpoint_lat")
  filename <- paste0('output/agent_map_t-', t, '.png')
  ggsave(filename=filename, plot=t_map, 
         width=180, height=135, unit='mm')
  
}



