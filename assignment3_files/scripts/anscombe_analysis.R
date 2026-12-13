# Assignment 3: Anscombe's Quartet

# Load the built-in dataset
data(anscombe)

# Fit four linear regression models
models <- list(
  lm(y1 ~ x1, data = anscombe),
  lm(y2 ~ x2, data = anscombe),
  lm(y3 ~ x3, data = anscombe),
  lm(y4 ~ x4, data = anscombe)
)

# Create the regression comparison table
regression_table <- data.frame(
  Dataset = c("I", "II", "III", "IV"),
  Intercept = sapply(models, function(m) coef(m)[1]),
  Slope = sapply(models, function(m) coef(m)[2]),
  R_squared = sapply(models, function(m) summary(m)$r.squared),
  Residual_SE = sapply(models, function(m) summary(m)$sigma)
)

regression_table[-1] <- round(regression_table[-1], 4)

print(regression_table, row.names = FALSE)

# Export the regression table
write.csv(
  regression_table,
  "assignment3_files/data/anscombe_regression.csv",
  row.names = FALSE
)

# Create a high-resolution PNG
png(
  "assignment3_files/images/anscombe_quartet.png",
  width = 2000,
  height = 1600,
  res = 200
)

# Configure a four-panel layout
par(
  mfrow = c(2, 2),
  mar = c(4, 4, 3, 1),
  oma = c(0, 0, 4, 0),
  family = "serif",
  las = 1
)

# Define different colors for each dataset
colors <- c(
  "#243B53",
  "#287C7E",
  "#B7791F",
  "#864C72"
)

# Define different plotting characters
symbols <- c(16, 17, 15, 18)

# Define different regression line types
line_types <- c(1, 2, 3, 4)

# Define panel titles
titles <- c(
  "I: Linear Relationship",
  "II: Nonlinear Relationship",
  "III: Influential Outlier",
  "IV: High-Leverage Point"
)

# Generate all four scatterplots
for (i in 1:4) {
  
  x <- anscombe[[paste0("x", i)]]
  y <- anscombe[[paste0("y", i)]]
  
  plot(
    x, y,
    main = titles[i],
    xlab = "X",
    ylab = "Y",
    xlim = c(3, 20),
    ylim = c(2, 14),
    col = colors[i],
    pch = symbols[i],
    cex = 1.4
  )
  
  # Add the fitted regression line
  abline(
    models[[i]],
    col = colors[i],
    lty = line_types[i],
    lwd = 2
  )
}

# Add an overall title
mtext(
  "Anscombe's Quartet: Similar Statistics, Different Patterns",
  outer = TRUE,
  cex = 1.4,
  font = 2
)

# Save the visualization
dev.off()