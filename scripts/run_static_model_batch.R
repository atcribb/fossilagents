# Run the static model 20 times with independent random seeds and output folders.

library(rgplates)
library(ggplot2)
library(palaeoverse)
library(PaleoClimR)
library(R.utils)
sourceDirectory("R/", modifiedOnly = FALSE)

# Supply the cGENIE configuration path when prompted, or set it before sourcing
world_state <- "~/Desktop/Manucripts/phanero_cgenie/muffin.CB.L23z_201_z32.BASES-1.config"

# this script with: world_state <- "path/to/file.config"
if (!exists("world_state", inherits = TRUE) || length(world_state) != 1 ||
    is.na(world_state) || !nzchar(world_state)) {
  world_state <- readline("Path to cGENIE world_state configuration: ")
}
world_state <- path.expand(world_state)
if (!file.exists(world_state)) {
  stop("world_state file does not exist: ", world_state)
}

n_runs <- 50
timesteps <- 20
output_root <- "output"
dir.create(output_root, recursive = TRUE, showWarnings = FALSE)

for (run_id in seq_len(n_runs)) {
  # Distinct reproducible seeds make each run independent but repeatable.
  set.seed(540L + run_id)
  run_timestamp <- format(Sys.time(), "%Y-%m-%d-%H:%M")
  run_dir <- file.path(output_root, paste0(run_timestamp, "-run-", sprintf("%02d", run_id)))
  dir.create(run_dir, recursive = TRUE, showWarnings = FALSE)

  make_initial_map <- FALSE
  source("scripts/initialise_simulated_agent_population.R")

  agent_population_history$timestep_0 <- subset(
    agent_population_history$timestep_0,
    !is.na(overall_suitability)
  )
  message("Starting run ", run_id, "/", n_runs, " in ", run_dir)

  for (t in seq_len(timesteps)) {
    agent_population_history <- update_agents(
      agents = agent_population_history[[paste0("timestep_", t - 1L)]],
      timestep = t,
      history_list = agent_population_history,
      world_file = world_state,
      carrying_capacity = 750
    )
    message("Run ", run_id, ": finished timestep ", t)
  }

  # for (t in 0L:timesteps) {
  #   agents <- agent_population_history[[paste0("timestep_", t)]]
  #   t_map <- agent_map(agents, 201, "midpoint_lng", "midpoint_lat")
  #   ggsave(
  #     filename = file.path(run_dir, sprintf("agent_map_t-%d.png", t)),
  #     plot = t_map,
  #     width = 180,
  #     height = 135,
  #     units = "mm"
  #   )
  # }

  saveRDS(
    agent_population_history,
    file = file.path(run_dir, paste0("agent_population_history-", run_timestamp, ".rds"))
  )
}
