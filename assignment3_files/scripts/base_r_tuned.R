# Assignment 3: Part 3
# Fine-tuning Base R Graphics
# Adapted from Paul Murrell's R Graphics examples

# Original data
x <- c(0.5, 2, 4, 8, 12, 16)

y1 <- c(1, 1.3, 1.9, 3.4, 3.9, 4.8)

y2 <- c(4, 0.8, 0.5, 0.45, 0.4, 0.3)

# Custom colour palette
navy <- "#243B53"
teal <- "#287C7E"

# Create high-resolution image
png(
  "assignment3_files/images/base_r_tuned.png",
  width = 1800,
  height = 1200,
  res = 200
)

# Customize graphical parameters
# family = serif changes the font
par(
  mfrow = c(1, 1),
  family = "serif",
  las = 1,
  mar = c(5, 5, 4, 5),
  cex = 1
)

# Initialize plotting region
plot.new()

# Define coordinate ranges
plot.window(c(0, 16), c(0, 6))

# Add subtle horizontal gridlines
abline(
  h = seq(0, 6, 2),
  col = "gray90",
  lty = 1
)

# Draw first series using navy
lines(
  x, y1,
  col = navy,
  lwd = 2.5,
  lty = 1
)

# Draw second series using teal
lines(
  x, y2,
  col = teal,
  lwd = 2.5,
  lty = 2
)

# Use diamond-shaped plotting characters
points(
  x, y1,
  pch = 23,
  bg = navy,
  col = navy,
  cex = 1.8
)

# Use triangular plotting characters
points(
  x, y2,
  pch = 24,
  bg = "white",
  col = teal,
  cex = 1.8,
  lwd = 1.5
)

# Draw the three axes
axis(1, at = seq(0, 16, 4))

axis(
  2, at = seq(0, 6, 2),
  col.axis = navy
)

axis(
  4, at = seq(0, 6, 2),
  col.axis = teal
)

# Draw U-shaped plot border
box(bty = "u", col = "gray60")

# Add axis labels
mtext("Travel Time (s)", side = 1, line = 3)

mtext(
  "Responses per Travel",
  side = 2, line = 3,
  las = 0, col = navy
)

mtext(
  "Responses per Second",
  side = 4, line = 3,
  las = 0, col = teal
)

# Add title and subtitle
title(
  main = "Travel Time and Response Patterns",
  sub = "Bird 131"
)

# Add a legend to distinguish the series
legend(
  "topright",
  legend = c(
    "Responses per Travel",
    "Responses per Second"
  ),
  col = c(navy, teal),
  pch = c(23, 24),
  pt.bg = c(navy, "white"),
  lty = c(1, 2),
  lwd = 2,
  bty = "n",
  cex = 0.8
)

# Save the image
dev.off()