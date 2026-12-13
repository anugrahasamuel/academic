# Assignment 3: Anatomy of a Chart
# Part 1: Documenting a Base R Scatterplot
# Adapted from Paul Murrell's R Graphics examples

# Create a PNG file to save the finished visualization.
png("assignment3_files/images/murrell_chart.png",
    width = 1800, height = 1200, res = 200)

# Set a single-panel plotting layout.
par(mfrow = c(1, 1))

# Store the six travel time observations in seconds.
x <- c(0.5, 2, 4, 8, 12, 16)

# Store responses per travel.
y1 <- c(1, 1.3, 1.9, 3.4, 3.9, 4.8)

# Store responses per second.
y2 <- c(4, 0.8, 0.5, 0.45, 0.4, 0.3)

# Set horizontal tick labels, plot margins and text size.
par(las = 1, mar = c(4, 4, 2, 4), cex = 0.7)

# Initialize an empty plotting area.
plot.new()

# Establish the horizontal and vertical coordinate ranges.
plot.window(range(x), c(0, 6))

# Connect the responses-per-travel observations.
lines(x, y1)

# Connect the responses-per-second observations.
lines(x, y2)

# Add filled circular markers for the first data series.
points(x, y1, pch = 16, cex = 2)

# Add white-filled circular markers for the second series.
points(x, y2, pch = 21, bg = "white", cex = 2)

# Set subsequent graphical elements and axes to gray.
par(col = "gray50", fg = "gray50",
    col.axis = "gray50")

# Draw the bottom horizontal axis at intervals of four seconds.
axis(1, at = seq(0, 16, 4))

# Draw the left vertical axis at intervals of two units.
axis(2, at = seq(0, 6, 2))

# Draw the right vertical axis using the same scale.
axis(4, at = seq(0, 6, 2))

# Draw a U-shaped border around the plotting area.
box(bty = "u")

# Add the horizontal axis label below the plot.
mtext("Travel Time (s)", side = 1,
      line = 2, cex = 0.8)

# Add the left vertical axis label.
mtext("Responses per Travel", side = 2,
      line = 2, las = 0, cex = 0.8)

# Add the right vertical axis label.
mtext("Responses per Second", side = 4,
      line = 2, las = 0, cex = 0.8)

# Identify the observed bird with a text annotation.
text(4, 5, "Bird 131")

# Reset margins and graphical colors.
par(mar = c(5.1, 4.1, 4.1, 2.1),
    col = "black", fg = "black",
    col.axis = "black")

# Close the graphics device and save the PNG file.
dev.off()