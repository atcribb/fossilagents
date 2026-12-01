# Plot functional group persistence across model timesteps.

#==== packages ==== 
library(ggplot2)
library(R.utils)
library(paletteer)

#==== Model output ==== 
model_output_directory <- 'output/2026-01-12/'
model_files <- list.files(
  model_output_directory,
  pattern='\\.rds$',
  full.names=TRUE
)
if(length(model_files) == 0L){
  stop('No model output RDS files found in ', model_output_directory)
}

first_history <- readRDS(model_files[1])
timestep_names <- names(first_history)
timestep_numbers <- as.integer(sub('^timestep_', '', timestep_names))
if(anyNA(timestep_numbers)){
  stop('Model history names must use the format timestep_<number>.')
}

#==== Record presence of each group in each run and timestep ==== 
group_presence <- data.frame()
all_groups <- character()

for(model_no in seq_along(model_files)){
  model_history <- readRDS(model_files[model_no])

  for(i in seq_along(timestep_names)){
    timestep_agents <- model_history[[timestep_names[i]]]
    present_groups <- if(
      is.null(timestep_agents) || nrow(timestep_agents) == 0L
    ){
      character()
    } else {
      unique(as.character(timestep_agents$group_tag))
    }
    present_groups <- present_groups[!is.na(present_groups)]
    all_groups <- union(all_groups, present_groups)

    group_presence <- rbind(
      group_presence,
      data.frame(
        model_no=model_no,
        timestep=timestep_numbers[i],
        group_tag=present_groups,
        present=TRUE,
        stringsAsFactors=FALSE
      )
    )
  }
}

if(length(all_groups) == 0L){
  stop('No functional groups were found in the model histories.')
}
group_order <- as.character(sort(as.numeric(all_groups), decreasing=TRUE))
group_colours <- c(
  '#A61C3C', '#176B87', '#D97706', '#573B8A', '#397A3B',
  '#C43D63', '#2855A6', '#8A5A00', '#008577', '#A43B9A',
  '#6D7F00', '#D04A1E', '#3D4C7D', '#A13F00', '#007C91',
  '#7B2D26', '#526B2D', '#8B4F78', '#345995', '#B45F06'
)
if(length(group_order) > length(group_colours)){
  stop('The custom colour scale supports up to 20 functional groups.')
}
names(group_colours) <- as.character(seq_along(group_colours))

# Add explicit absences so proportions use every model run as the denominator.
presence_grid <- expand.grid(
  model_no=seq_along(model_files),
  timestep=timestep_numbers,
  group_tag=all_groups,
  stringsAsFactors=FALSE
)
presence_grid$present <- FALSE
presence_key <- paste(
  group_presence$model_no,
  group_presence$timestep,
  group_presence$group_tag,
  sep='|'
)
grid_key <- paste(
  presence_grid$model_no,
  presence_grid$timestep,
  presence_grid$group_tag,
  sep='|'
)
presence_grid$present[match(presence_key, grid_key)] <- TRUE

longevity_data <- aggregate(
  present ~ timestep + group_tag,
  data=presence_grid,
  FUN=mean
)

#==== Plot group persistence ==== 
longevity_data$group_tag <- factor(
  longevity_data$group_tag,
  levels=rev(group_order)
)


longevity_plot <- ggplot(
  longevity_data,
  aes(xmin=timestep - 0.5, xmax=timestep + 0.5,
      ymin=match(group_tag, group_order) - 0.4,
      ymax=match(group_tag, group_order) + 0.4,
      fill=group_tag, alpha=present)
) +
  geom_rect(color=NA) +
  scale_x_continuous(
    breaks=timestep_numbers,
    limits=c(min(timestep_numbers) - 0.5, max(timestep_numbers) + 0.5),
    expand=c(0,0)
  ) +
  scale_y_continuous(
    breaks=seq_along(group_order),
    labels=group_order
  ) +
  scale_fill_manual(values=group_colours, drop=FALSE) +
  scale_alpha_continuous(
    name='Runs with group present',
    labels=scales::label_percent(),
    range=c(0, 0.9),
    limits=c(0, 1),
    na.value=0
  ) +
  labs(
    title='Functional group persistence across timesteps',
    subtitle='Opacity showing model agreement on functional group persistence',
    x='Timestep',
    y='Functional group',
    fill='Functional group'
  ) +
  theme_bw(base_size=10) +
  theme(plot.title = element_text(size=12, color = 'black', face = "bold"),
        plot.subtitle = element_text(size=10), 
        axis.title = element_text(size=9), 
        strip.text = element_text(color = 'black', face = "bold"),
        panel.grid=element_blank())

ggsave(filename='output/figures/agent_longevity_2026-01-12.png', 
       plot=longevity_plot,
       height=150, width=200, unit='mm')
