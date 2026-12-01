# Initialise simulated local populations on coastal cells using ETE cluster traits.

init_simulated_population <- function(
    total_population,
    cluster_traits_path='data/group_cluster_traits.RData',
    ete_data_path='data/ETE_genera_cluster_traits.RData',
    coast_mask_path='data/masks/ocean_land_coast.RData',
    latitude_sd=20,
    resolution=2){

  if(length(total_population) != 1L || !is.numeric(total_population) ||
     is.na(total_population) || !is.finite(total_population) ||
     total_population < 1 || total_population != floor(total_population) ||
     total_population > .Machine$integer.max){
    stop('total_population must be one positive whole number.')
  }
  if(length(latitude_sd) != 1L || !is.numeric(latitude_sd) ||
     is.na(latitude_sd) || !is.finite(latitude_sd) || latitude_sd <= 0){
    stop('latitude_sd must be one positive finite number of degrees.')
  }
  if(length(resolution) != 1L || !is.numeric(resolution) || is.na(resolution) ||
     resolution < 0 || resolution != floor(resolution)){
    stop('resolution must be one non-negative whole number.')
  }
  input_paths <- c(cluster_traits_path, ete_data_path, coast_mask_path)
  if(any(!file.exists(input_paths))){
    stop('All cluster trait, ETE occurrence, and coast mask files must exist.')
  }

  cluster_environment <- new.env(parent=emptyenv())
  load(cluster_traits_path, envir=cluster_environment)
  if(!exists('cluster_dataset', envir=cluster_environment, inherits=FALSE)){
    stop('Cluster trait file must contain an object named cluster_dataset.')
  }
  cluster_traits <- cluster_environment$cluster_dataset

  ete_environment <- new.env(parent=emptyenv())
  load(ete_data_path, envir=ete_environment)
  if(!exists('ETE_trait_data', envir=ete_environment, inherits=FALSE)){
    stop('ETE data file must contain an object named ETE_trait_data.')
  }
  ete_traits <- ete_environment$ETE_trait_data

  required_trait_columns <- c(
    'cluster', 'temp_med', 'temp_IQR', 'O2_med', 'O2_IQR',
    'Cexp_med', 'Cexp_IQR', 'dominant_mobility', 'dominant_attachment',
    'dominant_sediment_relationship', 'dominant_infaunal_depth',
    'dominant_resource_location', 'dominant_resource_acquisition'
  )
  if(!is.data.frame(cluster_traits) ||
     !all(required_trait_columns %in% names(cluster_traits))){
    stop('Cluster trait data is missing one or more required trait columns.')
  }
  if(!is.data.frame(ete_traits) || !all(c('cluster') %in% names(ete_traits))){
    stop('ETE occurrence data must be a data frame with a cluster column.')
  }
  cluster_counts <- table(ete_traits$cluster, useNA='no')
  clusters <- intersect(as.character(cluster_traits$cluster), names(cluster_counts))
  if(length(clusters) == 0L){
    stop('No clusters are shared by the ETE occurrences and cluster trait data.')
  }
  cluster_traits <- cluster_traits[
    match(clusters, as.character(cluster_traits$cluster)),
    ,
    drop=FALSE
  ]
  if(anyDuplicated(as.character(cluster_traits$cluster))){
    stop('Cluster trait data must have exactly one row per cluster.')
  }
  cluster_weights <- as.numeric(cluster_counts[clusters])
  cluster_weights <- cluster_weights / sum(cluster_weights)

  # Draw initial latitude and cluster assignments with proportions based on the ETE data.
  mask_environment <- new.env(parent=emptyenv())
  load(coast_mask_path, envir=mask_environment)
  if(!exists('ocean_land_coast_mask', envir=mask_environment, inherits=FALSE)){
    stop('Coast mask file must contain an object named ocean_land_coast_mask.')
  }
  coast_mask <- mask_environment$ocean_land_coast_mask
  if(is.null(dim(coast_mask)) || is.null(rownames(coast_mask)) ||
     is.null(colnames(coast_mask))){
    stop('Coast mask must be a matrix with latitude row names and longitude column names.')
  }
  coast_indices <- which(coast_mask == 'coast', arr.ind=TRUE)
  if(nrow(coast_indices) == 0L){
    stop('Coast mask contains no coastal cells.')
  }
  coastal_cells <- data.frame(
    lat=as.numeric(rownames(coast_mask)[coast_indices[, 'row']]),
    lng=as.numeric(colnames(coast_mask)[coast_indices[, 'col']])
  )
  coastal_cells <- coastal_cells[is.finite(coastal_cells$lat) &
                                   is.finite(coastal_cells$lng), , drop=FALSE]
  if(nrow(coastal_cells) == 0L){
    stop('Coast mask coordinates must be numeric and finite.')
  }
  latitude_rows <- sort(unique(coastal_cells$lat))
  latitude_weights <- stats::dnorm(latitude_rows, mean=0, sd=latitude_sd)
  latitude_weights <- latitude_weights / sum(latitude_weights)
  sampled_latitude_indices <- sample.int(
    length(latitude_rows), total_population, replace=TRUE, prob=latitude_weights
  )
  sampled_latitudes <- latitude_rows[sampled_latitude_indices]
  sampled_longitudes <- numeric(total_population)
  for(i in seq_len(total_population)){
    available_longitudes <- coastal_cells$lng[coastal_cells$lat == sampled_latitudes[i]]
    sampled_longitudes[i] <- available_longitudes[
      sample.int(length(available_longitudes), 1L)
    ]
  }
  cluster_indices <- sample(
    seq_along(clusters), total_population, replace=TRUE, prob=cluster_weights
  )
  selected_traits <- cluster_traits[cluster_indices, , drop=FALSE]

  agent_population <- data.frame(
    agent_id=paste0('sim.', selected_traits$cluster, '.', seq_len(total_population)),
    group_tag=selected_traits$cluster,
    temp_med=selected_traits$temp_med,
    temp_IQR=selected_traits$temp_IQR,
    O2_med=selected_traits$O2_med,
    O2_IQR=selected_traits$O2_IQR,
    Cexp_med=selected_traits$Cexp_med,
    Cexp_IQR=selected_traits$Cexp_IQR,
    mobility=selected_traits$dominant_mobility,
    attachment=selected_traits$dominant_attachment,
    infaunal_depth=selected_traits$dominant_infaunal_depth,
    resource_location=selected_traits$dominant_resource_location,
    resource_acquisition=selected_traits$dominant_resource_acquisition,
    lat=sampled_latitudes,
    lng=sampled_longitudes,
    adapted_temp_med=selected_traits$temp_med,
    adapted_O2_med=selected_traits$O2_med,
    adapted_Cexp_med=selected_traits$Cexp_med,
    stringsAsFactors=FALSE
  )

  h3_info <- get_cell_ids(
    agent_population, 'lat', 'lng', resolution=resolution
  )
  agent_population$cell_id <- h3_info$cell_ids
  agent_population$midpoint_lng <- h3_info$h3_midpoints[, 'lng']
  agent_population$midpoint_lat <- h3_info$h3_midpoints[, 'lat']

  return(agent_population)
  
}
