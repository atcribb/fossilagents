#Retrieve a specified across a batch of model runs to prepare for plotting

retrieve_timestep <- function(model_output_directory, timestep){
  
  # Get a list of all of the RDS files in the directory 
  file_names <- list.files(model_output_directory)
  
  # Open the first file 
  first_file_name <- paste0(model_output_directory, file_names[1])
  first_model <- readRDS(first_file_name)
  
  # Use the first model .rds output to bind everything else to 
  models_at_time <- first_model[[timestep]]
  models_at_time$model_no <- 1
  
  for(model_no in 2:length(file_names)){
    
    next_file_name <- paste0(model_output_directory, file_names[model_no])
    next_model <- readRDS(next_file_name)
    next_model_at_time <- next_model[[timestep]]
    next_model_at_time$model_no <- model_no
    models_at_time <- rbind(models_at_time, next_model_at_time)
  
  }
  
  return(models_at_time)

}

