#Create a heatmap of agent locations at each timestep 
#h3 grid, resolution 2 

#==== packages and functions ====#
library(ggplot2)
library(R.utils)
library(h3jsr)
library(rgplates)
library(paletteer)
sourceDirectory("R/", modifiedOnly = FALSE)

#==== get rgplates ====#
# get map shapes 
coastlines <- rgplates::reconstruct('coastlines', age=201, model='PALEOMAP')
edge <- mapedge()
proj <- 'ESRI:54030'
coasts_sf <- st_transform(coastlines, crs=proj)
edge_sf <- st_transform(edge, crs=proj)

#==== Loop to plot all timesteps ====#
total_timesteps <- 21
t_nums <- seq(from=0, to=total_timesteps-1, by=1)
timestep_names <- c()
for(t in 1:length(t_nums)){timestep_names[t] <- paste('timestep_',t_nums[t],sep="")}
timestep_names


for(i in 1:length(timestep_names)){
    
    timestep <- timestep_names[i]
    t <- i-1
    #==== Agent data input ====#
    t_agents <- retrieve_timestep('output/2026-01-12/', timestep) 
    
    #==== Format agent data ====#
    t_agents_heatmap <- as.data.frame(table(t_agents$cell_id), stringsAsFactors=FALSE)
    colnames(t_agents_heatmap) <- c('cell_id', 'n_agents')
    t_agents_heatmap$n_agents <- as.integer(t_agents_heatmap$n_agents)
    t_agents_heatmap <- t_agents_heatmap[t_agents_heatmap$n_agents > 0L, , drop=FALSE]
    t_agents_heatmap$proportion <- t_agents_heatmap$n_agents / sum(t_agents_heatmap$n_agents)
    
    t_agents_hexagons <- h3jsr::cell_to_polygon(t_agents_heatmap$cell_id, simple=FALSE)
    t_agents_hexagons$proportion <- t_agents_heatmap$proportion[
      match(t_agents_hexagons$h3_address, t_agents_heatmap$cell_id)
    ]
    t_agents_hexagons$n_agents <- t_agents_heatmap$n_agents[
      match(t_agents_hexagons$h3_address, t_agents_heatmap$cell_id)
    ]
    
    t_agents_map <- ggplot(t_agents_hexagons) +
                    geom_sf(data=edge_sf, fill='gray99') +
                    geom_sf(data=coasts_sf, fill='#e8e5dc', col='#aab6b4') +
                    geom_sf(aes(fill=n_agents), color=NA) +
                    scale_fill_paletteer_c(
                      name='Share of agents',
                      palette="harrypotter::lunalovegood",
                      direction=-1,
                      labels=scales::label_percent()
                    ) +
                    labs(
                      title = "Agent population distribution",
                      subtitle = paste("Densities of agents across all model runs at time = ", t, sep=" "),
                      caption = "h3 hexagon grid cells, resolution = 2",
                      x = "Longitude", y = "Latitude",
                    ) +
                    theme_minimal(base_size = 9) +
                    theme(
                      plot.title = element_text(size=10, color = 'black', face = "bold"),
                      plot.subtitle = element_text(size=9), 
                      axis.title = element_text(size=9), 
                      strip.text = element_text(color = 'black', face = "bold"),
                      panel.grid.minor = element_blank(),
                      plot.caption = element_text(size=7, hjust = 0),
                      legend.position='none'
                    )
    
    # Save map
    filename <- paste('output/figures/heatmaps/2026-01-12/agent_heatmap_',t,'.png',sep="")
    ggsave(filename=filename,
           plot=t_agents_map,
           width=210, height=110, unit='mm')

}
