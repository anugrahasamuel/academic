# Assignment 3: Part 4
# Reproducing the customized chart using ggplot2
# Adapted from Paul Murrell's R Graphics examples

library(ggplot2)

# Original data
x <- c(0.5, 2, 4, 8, 12, 16)

y1 <- c(1, 1.3, 1.9, 3.4, 3.9, 4.8)

y2 <- c(4, 0.8, 0.5, 0.45, 0.4, 0.3)

# Convert observations into long-format data
bird_data <- data.frame(
  Travel_Time = rep(x, 2),
  Responses = c(y1, y2),
  Measure = rep(
    c("Responses per Travel",
      "Responses per Second"),
    each = length(x)
  )
)

# Set the order of the two measures
bird_data$Measure <- factor(
  bird_data$Measure,
  levels = c(
    "Responses per Travel",
    "Responses per Second"
  )
)

# Define custom colours
navy <- "#243B53"
teal <- "#287C7E"

# Construct the ggplot2 visualization
p <- ggplot(
  bird_data,
  aes(
    x = Travel_Time,
    y = Responses,
    colour = Measure,
    shape = Measure,
    linetype = Measure,
    fill = Measure
  )
) +
  
  # Connect observations
  geom_line(linewidth = 1) +
  
  # Add customized plotting characters
  geom_point(size = 4, stroke = 1) +
  
  # Apply custom colours
  scale_colour_manual(
    values = c(navy, teal)
  ) +
  
  # Apply custom plotting characters
  scale_shape_manual(
    values = c(23, 24)
  ) +
  
  # Apply custom marker fill colours
  scale_fill_manual(
    values = c(navy, "white")
  ) +
  
  # Apply solid and dashed lines
  scale_linetype_manual(
    values = c("solid", "dashed")
  ) +
  
  # Configure the horizontal axis
  scale_x_continuous(
    breaks = seq(0, 16, 4),
    limits = c(0, 16)
  ) +
  
  # Configure primary and secondary vertical axes
  scale_y_continuous(
    breaks = seq(0, 6, 2),
    limits = c(0, 6),
    sec.axis = dup_axis(
      name = "Responses per Second"
    )
  ) +
  
  # Add titles and axis labels
  labs(
    title = "Travel Time and Response Patterns",
    subtitle = "Bird 131",
    x = "Travel Time (s)",
    y = "Responses per Travel",
    colour = NULL,
    shape = NULL,
    fill = NULL,
    linetype = NULL
  ) +
  
  # Apply serif typography
  theme_classic(
    base_family = "serif",
    base_size = 14
  ) +
  
  # Customize the chart appearance
  theme(
    plot.title = element_text(
      face = "bold",
      hjust = 0.5
    ),
    
    plot.subtitle = element_text(
      hjust = 0.5
    ),
    
    axis.title.y.left = element_text(
      colour = navy
    ),
    
    axis.title.y.right = element_text(
      colour = teal
    ),
    
    axis.text.y.left = element_text(
      colour = navy
    ),
    
    axis.text.y.right = element_text(
      colour = teal
    ),
    
    panel.grid.major.y = element_line(
      colour = "gray90",
      linewidth = 0.4
    ),
    
    legend.position = "bottom",
    
    legend.text = element_text(
      size = 11
    ),
    
    plot.margin = margin(15, 15, 15, 15)
  )

# Display the chart
print(p)

# Export the visualization
ggsave(
  filename = "assignment3_files/images/ggplot_chart.png",
  plot = p,
  width = 9,
  height = 6,
  dpi = 200,
  bg = "white"
)