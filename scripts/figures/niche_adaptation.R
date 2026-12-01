# Plot adapted niche values across timesteps and model runs.

#==== packages and functions ==== والر
library(ggplot2)
library(R.utils)
sourceDirectory("R/", modifiedOnly = FALSE)

#==== Model output ==== 
model_output_directory <- 'output/2026-01-12/'
model_files <- list.files(
  model_output_directory,
  pattern='\\.rds$',
  full.names=TRUE
)
total_timesteps <- 21
timestep_numbers <- seq(from=0, to=total_timesteps-1L, by=1L)
timestep_names <- paste0('timestep_', timestep_numbers)

#==== Summarise adapted niche medians within each run ==== 
niche_variables <- c(
  adapted_temp_med='Temperature (°C)',
  adapted_O2_med='Oxygen (µM)',
  adapted_Cexp_med='Cexp'
)
niche_summaries <- data.frame()

for(model_no in seq_along(model_files)){
  model_history <- readRDS(model_files[model_no])

  for(i in seq_along(timestep_names)){
    timestep_agents <- model_history[[timestep_names[i]]]
    if(is.null(timestep_agents) || nrow(timestep_agents) == 0L){
      next
    }

    for(variable in names(niche_variables)){
      values <- as.numeric(timestep_agents[[variable]])
      values <- values[is.finite(values)]
      if(length(values) == 0L){
        next
      }

      niche_summaries <- rbind(
        niche_summaries,
        data.frame(
          model_no=model_no,
          timestep=timestep_numbers[i],
          group_tag='All agents',
          niche=variable,
          median=stats::median(values),
          stringsAsFactors=FALSE
        )
      )

      for(group in unique(timestep_agents$group_tag)){
        group_values <- as.numeric(
          timestep_agents[[variable]][timestep_agents$group_tag == group]
        )
        group_values <- group_values[is.finite(group_values)]
        if(length(group_values) == 0L){
          next
        }
        niche_summaries <- rbind(
          niche_summaries,
          data.frame(
            model_no=model_no,
            timestep=timestep_numbers[i],
            group_tag=as.character(group),
            niche=variable,
            median=stats::median(group_values),
            stringsAsFactors=FALSE
          )
        )
      }
    }
  }
}

# Calculate signed percentage change from each run's own timestep 0 median.
baseline_values <- niche_summaries[
  niche_summaries$timestep == 0,
  c('model_no', 'group_tag', 'niche', 'median')
]
names(baseline_values)[names(baseline_values) == 'median'] <- 'initial_median'
niche_summaries <- merge(
  niche_summaries,
  baseline_values,
  by=c('model_no', 'group_tag', 'niche'),
  all.x=TRUE
)
niche_summaries$percent_change <- ifelse(
  is.finite(niche_summaries$initial_median) & niche_summaries$initial_median != 0,
  100 * (niche_summaries$median - niche_summaries$initial_median) /
    abs(niche_summaries$initial_median),
  NA_real_
)

# The bands show the minimum to maximum run-level median at each timestep.
range_summaries <- aggregate(
  cbind(median, percent_change) ~ timestep + group_tag + niche,
  data=niche_summaries,
  FUN=function(values) c(
    min=min(values, na.rm=TRUE),
    max=max(values, na.rm=TRUE),
    mean=mean(values, na.rm=TRUE),
    sd=sd(values, na.rm=TRUE)
  )
)
for(summary_variable in c('median', 'percent_change')){
  summary_values <- range_summaries[[summary_variable]]
  range_summaries[[paste0(summary_variable, '_minimum')]] <- summary_values[, 'min']
  range_summaries[[paste0(summary_variable, '_maximum')]] <- summary_values[, 'max']
  range_summaries[[paste0(summary_variable, '_mean')]] <- summary_values[, 'mean']
  range_summaries[[paste0(summary_variable, '_sd')]] <- summary_values[, 'sd']
  range_summaries[[summary_variable]] <- NULL
}

#==== Plot all agents and each functional group ==== 
for(variable in names(niche_variables)){
  niche_data <- range_summaries[
    range_summaries$niche == variable & range_summaries$group_tag != 'All agents',
    , drop=FALSE
  ]

  niche_plot <- ggplot(
    niche_data,
    aes(x=timestep, color=group_tag, fill=group_tag, group=group_tag)
  ) +
    # geom_ribbon(
    #   aes(ymin=median_minimum, ymax=median_maximum),
    #   alpha=0.18, color=NA
    # ) +
    # geom_line(aes(y=median_mean), linewidth=0.7) +
    geom_ribbon(
      aes(ymin=percent_change_mean-percent_change_sd, ymax=percent_change_mean+percent_change_sd),
      alpha=0.18, color=NA
    ) +
    geom_line(aes(y=percent_change_mean), linewidth=0.7, linetype='dashed') +
    labs(
      title=paste(niche_variables[[variable]], 'niche by functional group'),
      subtitle=paste(
        'Change in niche median relative to initial niche, across all model runs'
      ),
      x='Timestep',
      y=paste('Median adapted', niche_variables[[variable]],
              ' / percent change (dashed)'),
      color='Functional group',
      fill='Functional group'
    ) +
    theme_minimal(base_size=12)

  print(niche_plot)
}

#==== Plot niche shifts across all agents ==== 
for(variable in names(niche_variables)){
  all_agents_data <- range_summaries[
    range_summaries$niche == variable & range_summaries$group_tag == 'All agents',
    , drop=FALSE
  ]

  all_agents_median_plot <- ggplot(all_agents_data, aes(x=timestep)) +
    geom_ribbon(
      aes(ymin=median_mean-median_sd, ymax=median_mean+median_sd),
      fill='#8ecae6', alpha=0.45
    ) +
    geom_line(aes(y=median_mean), color='#023047', linewidth=0.8) +
    labs(
      title=paste(niche_variables[[variable]], 'median across all agents'),
      subtitle='Median adapted niche; ribbon shows the model run range',
      x='Timestep',
      y=paste('Adapted', niche_variables[[variable]], 'median')
    ) +
    theme_minimal(base_size=12)

  all_agents_plot <- ggplot(all_agents_data, aes(x=timestep)) +
    geom_ribbon(
      aes(ymin=percent_change_minimum, ymax=percent_change_maximum),
      fill='#8ecae6', alpha=0.45
    ) +
    geom_line(
      aes(y=percent_change_mean),
      color='#023047', linewidth=0.8, linetype='dashed'
    ) +
    labs(
      title=paste(niche_variables[[variable]], 'niche shift across all agents'),
      subtitle='Median change from the initial niche; ribbon shows the model run range',
      x='Timestep',
      y='Change from initial niche median (%)'
    ) +
    theme_minimal(base_size=12)

  print(all_agents_median_plot)
  print(all_agents_plot)
}
