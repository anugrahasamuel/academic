
# ==========================================================
# EPPS 6356 - Assignment 5
# Base R Graphics, ggplot2 and Output Formats
# ==========================================================

# 1. DATA PREPARATION --------------------------------------

hpi_raw <- readxl::read_excel(
  "happy_planet_index.xlsx",
  sheet = "All Data",
  range = "A2:U3126"
)

hpi_2025 <- subset(hpi_raw, Year == 2025)

hpi_data <- data.frame(
  country = hpi_2025$Country,
  continent = hpi_2025$Continent,
  life_expectancy = as.numeric(hpi_2025$`Life Expectancy`),
  hpi = as.numeric(hpi_2025$HPI)
)

hpi_data <- subset(hpi_data, !is.na(hpi))

hpi_data$region <- factor(
  hpi_data$continent,
  levels = 1:8,
  labels = c(
    "Latin America",
    "N. America & Oceania",
    "Western Europe",
    "Middle East & N. Africa",
    "Africa",
    "South Asia",
    "E. Europe & Central Asia",
    "East Asia"
  )
)

hpi_data <- subset(hpi_data, !is.na(region))

hpi_data$region <- droplevels(hpi_data$region)

print(nrow(hpi_data))
print(summary(hpi_data$hpi))

# Output folders

fig_dir <- "assignment05/figures"
export_dir <- "assignment05/exports"

dir.create(fig_dir, recursive = TRUE,
           showWarnings = FALSE)

dir.create(export_dir, recursive = TRUE,
           showWarnings = FALSE)

# 2. CUSTOM WINTER NAVY STYLE ------------------------------

navy <- "#193B59"
steel <- "#365B7D"
muted <- "#65869F"
ice <- "#B9CEDF"
background <- "#F2F5F8"

region_colors <- setNames(
  c(
    "#193B59", "#365B7D",
    "#65869F", "#8EADC4",
    "#B9CEDF", "#527D80",
    "#92B5B2", "#D0DFE8"
  ),
  levels(hpi_data$region)
)

source_note <- paste(
  "Source: Hot or Cool Institute,",
  "Happy Planet Index, 2025 data."
)

base_style <- function() {
  par(
    family = "sans",
    bg = background,
    col.axis = navy,
    col.lab = navy,
    col.main = navy,
    fg = navy,
    cex.axis = 0.85,
    cex.lab = 1,
    cex.main = 1.15,
    pch = 19,
    lwd = 1.5,
    lty = 1,
    las = 1,
    bty = "l",
    tcl = -0.25,
    mar = c(6, 5, 3.5, 2)
  )
}

add_source <- function() {
  mtext(
    source_note,
    side = 1,
    line = 4.7,
    adj = 0,
    cex = 0.7,
    col = navy
  )
}

# 3. SUMMARY DATA -----------------------------------------

region_means <- aggregate(
  hpi ~ region,
  data = hpi_data,
  FUN = mean
)

region_means <- region_means[
  order(region_means$hpi, decreasing = TRUE),
]

top10 <- head(
  hpi_data[order(-hpi_data$hpi), ],
  10
)

region_counts <- table(hpi_data$region)

pie_data <- data.frame(
  region = names(region_counts),
  count = as.numeric(region_counts)
)

pie_data$percent <-
  100 * pie_data$count / sum(pie_data$count)

pie_data$label <- paste0(
  round(pie_data$percent, 1), "%"
)

scatter_data <- subset(
  hpi_data,
  is.finite(life_expectancy) & is.finite(hpi)
)

hpi_mean <- mean(hpi_data$hpi)

hist_breaks <- pretty(
  range(hpi_data$hpi),
  n = 10
)

reg_model <- lm(
  hpi ~ life_expectancy,
  data = scatter_data
)

# ==========================================================
# PART 1 - BASE R GRAPHICS
# ==========================================================

# 4. HISTOGRAM ---------------------------------------------

base_histogram <- function() {
  op <- base_style()
  on.exit(par(op))
  
  hist(
    hpi_data$hpi,
    breaks = hist_breaks,
    col = muted,
    border = navy,
    main = "Distribution of HPI Scores, 2025",
    xlab = "Happy Planet Index (score)",
    ylab = "Number of countries"
  )
  
  abline(
    v = hpi_mean,
    col = navy,
    lwd = 2,
    lty = 2
  )
  
  legend(
    "topright",
    legend = paste(
      "Mean =", round(hpi_mean, 1)
    ),
    lty = 2,
    lwd = 2,
    col = navy,
    bty = "n"
  )
  
  add_source()
}

# 5. VERTICAL BAR CHART ------------------------------------

base_vertical <- function() {
  op <- base_style()
  on.exit(par(op))
  
  par(mar = c(9, 5, 3.5, 2))
  
  bp <- barplot(
    region_means$hpi,
    names.arg = region_means$region,
    col = region_colors[
      as.character(region_means$region)
    ],
    border = navy,
    main = "Average HPI by Region, 2025",
    ylab = "Mean HPI score",
    las = 2,
    cex.names = 0.65,
    ylim = c(0, max(region_means$hpi) * 1.2)
  )
  
  text(
    bp,
    region_means$hpi,
    labels = round(region_means$hpi, 1),
    pos = 3,
    cex = 0.75,
    col = navy
  )
  
  mtext("Region", side = 1, line = 7)
  
  mtext(
    source_note,
    side = 1,
    line = 8,
    adj = 0,
    cex = 0.7,
    col = navy
  )
}

# 6. HORIZONTAL BAR CHART ----------------------------------

base_horizontal <- function() {
  op <- base_style()
  on.exit(par(op))
  
  par(mar = c(6, 10, 3.5, 2))
  
  d <- top10[nrow(top10):1, ]
  
  bp <- barplot(
    d$hpi,
    names.arg = d$country,
    horiz = TRUE,
    las = 1,
    col = muted,
    border = navy,
    main = "Top 10 Countries by HPI, 2025",
    xlab = "Happy Planet Index (score)",
    xlim = c(0, max(d$hpi) * 1.18),
    cex.names = 0.85
  )
  
  text(
    d$hpi,
    bp,
    labels = round(d$hpi, 1),
    pos = 4,
    cex = 0.75,
    col = navy
  )
  
  mtext("Country", side = 2, line = 8)
  add_source()
}

# 7. PIE CHART ---------------------------------------------

base_pie <- function() {
  op <- base_style()
  on.exit(par(op))
  
  par(mar = c(5, 1, 4, 1))
  
  pie(
    pie_data$count,
    labels = paste0(
      pie_data$region, "\n", pie_data$label
    ),
    col = region_colors[pie_data$region],
    border = "white",
    main = "Regional Composition of Countries, 2025",
    clockwise = TRUE,
    cex = 0.75,
    radius = 0.78
  )
  
  mtext(
    source_note,
    side = 1,
    line = 2,
    adj = 0,
    cex = 0.7,
    col = navy
  )
}

# 8. BOXPLOT -----------------------------------------------

base_boxplot <- function() {
  op <- base_style()
  on.exit(par(op))
  
  par(mar = c(9, 5, 3.5, 2))
  
  boxplot(
    hpi ~ region,
    data = hpi_data,
    col = region_colors,
    border = navy,
    main = "Distribution of HPI by Region, 2025",
    ylab = "Happy Planet Index (score)",
    las = 2,
    cex.axis = 0.7,
    outline = TRUE
  )
  
  mtext("Region", side = 1, line = 7)
  
  mtext(
    source_note,
    side = 1,
    line = 8,
    adj = 0,
    cex = 0.7,
    col = navy
  )
}

# 9. SCATTERPLOT -------------------------------------------

base_scatter <- function() {
  op <- base_style()
  on.exit(par(op))
  
  plot(
    scatter_data$life_expectancy,
    scatter_data$hpi,
    pch = 19,
    col = muted,
    cex = 0.85,
    main = "Life Expectancy and HPI, 2025",
    xlab = "Life expectancy (years)",
    ylab = "Happy Planet Index (score)"
  )
  
  abline(
    reg_model,
    col = navy,
    lwd = 2,
    lty = 2
  )
  
  legend(
    "topleft",
    legend = c("Country", "Linear trend"),
    pch = c(19, NA),
    lty = c(NA, 2),
    col = c(muted, navy),
    lwd = 2,
    bty = "n",
    cex = 0.8
  )
  
  add_source()
}

# 10. SAVE ALL BASE R CHARTS -------------------------------

base_plots <- list(
  histogram = base_histogram,
  vertical_bar = base_vertical,
  horizontal_bar = base_horizontal,
  pie = base_pie,
  boxplot = base_boxplot,
  scatterplot = base_scatter
)

for (nm in names(base_plots)) {
  
  png(
    filename = file.path(
      fig_dir, paste0("base_", nm, ".png")
    ),
    width = 9,
    height = 6,
    units = "in",
    res = 200
  )
  
  base_plots[[nm]]()
  dev.off()
}

# ==========================================================
# PART 2 - GGPLOT2 GRAPHICS
# ==========================================================

library(ggplot2)

# 11. CUSTOM THEME -----------------------------------------

theme_mine <- function() {
  
  theme_minimal(
    base_size = 12,
    base_family = "sans"
  ) +
    
    theme(
      plot.background = element_rect(
        fill = background,
        color = NA
      ),
      panel.background = element_rect(
        fill = background,
        color = NA
      ),
      plot.title = element_text(
        face = "bold",
        color = navy,
        size = 15
      ),
      axis.title = element_text(
        color = navy,
        size = 11
      ),
      axis.text = element_text(
        color = navy,
        size = 9
      ),
      axis.line = element_line(
        color = navy,
        linewidth = 0.5
      ),
      axis.ticks = element_line(
        color = navy
      ),
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(
        color = "#DCE4EA",
        linewidth = 0.3
      ),
      legend.position = "bottom",
      legend.title = element_blank(),
      plot.caption = element_text(
        color = navy,
        size = 8,
        hjust = 0
      ),
      plot.margin = margin(15, 20, 15, 15)
    )
}

# 12. HISTOGRAM --------------------------------------------

gg_histogram <- ggplot(
  hpi_data,
  aes(x = hpi)
) +
  
  geom_histogram(
    breaks = hist_breaks,
    fill = muted,
    color = navy,
    closed = "right"
  ) +
  
  geom_vline(
    aes(
      xintercept = hpi_mean,
      linetype = "Mean HPI"
    ),
    color = navy,
    linewidth = 1
  ) +
  
  scale_linetype_manual(
    values = c("Mean HPI" = "dashed"),
    labels = paste(
      "Mean =", round(hpi_mean, 1)
    )
  ) +
  
  labs(
    title = "Distribution of HPI Scores, 2025",
    x = "Happy Planet Index (score)",
    y = "Number of countries",
    caption = source_note
  ) +
  
  theme_mine()

# 13. VERTICAL BAR CHART -----------------------------------

gg_vertical <- ggplot(
  region_means,
  aes(
    x = reorder(region, -hpi),
    y = hpi,
    fill = region
  )
) +
  
  geom_col(
    color = navy,
    width = 0.75
  ) +
  
  geom_text(
    aes(label = round(hpi, 1)),
    vjust = -0.5,
    size = 3,
    color = navy
  ) +
  
  scale_fill_manual(values = region_colors) +
  
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.15))
  ) +
  
  labs(
    title = "Average HPI by Region, 2025",
    x = "Region",
    y = "Mean HPI score",
    caption = source_note
  ) +
  
  theme_mine() +
  
  theme(
    legend.position = "none",
    axis.text.x = element_text(
      angle = 45,
      hjust = 1
    )
  )

# 14. HORIZONTAL BAR CHART ---------------------------------

gg_horizontal <- ggplot(
  top10,
  aes(
    x = reorder(country, hpi),
    y = hpi
  )
) +
  
  geom_col(
    fill = muted,
    color = navy,
    width = 0.75
  ) +
  
  geom_text(
    aes(label = round(hpi, 1)),
    hjust = -0.15,
    size = 3,
    color = navy
  ) +
  
  coord_flip() +
  
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.18))
  ) +
  
  labs(
    title = "Top 10 Countries by HPI, 2025",
    x = "Country",
    y = "Happy Planet Index (score)",
    caption = source_note
  ) +
  
  theme_mine()

# 15. PIE CHART --------------------------------------------

pie_data$region <- factor(
  pie_data$region,
  levels = levels(hpi_data$region)
)

gg_pie <- ggplot(
  pie_data,
  aes(
    x = "",
    y = count,
    fill = region
  )
) +
  
  geom_col(
    width = 1,
    color = "white"
  ) +
  
  geom_text(
    aes(label = label),
    position = position_stack(vjust = 0.5),
    size = 3,
    color = "white"
  ) +
  
  coord_polar(theta = "y") +
  
  scale_fill_manual(values = region_colors) +
  
  labs(
    title = "Regional Composition of Countries, 2025",
    caption = source_note
  ) +
  
  theme_mine() +
  
  theme(
    axis.title = element_blank(),
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    axis.line = element_blank(),
    panel.grid = element_blank()
  ) +
  
  guides(
    fill = guide_legend(ncol = 2)
  )

# 16. BOXPLOT ----------------------------------------------

gg_boxplot <- ggplot(
  hpi_data,
  aes(
    x = region,
    y = hpi,
    fill = region
  )
) +
  
  geom_boxplot(
    color = navy,
    outlier.color = navy,
    outlier.shape = 19
  ) +
  
  scale_fill_manual(values = region_colors) +
  
  labs(
    title = "Distribution of HPI by Region, 2025",
    x = "Region",
    y = "Happy Planet Index (score)",
    caption = source_note
  ) +
  
  theme_mine() +
  
  theme(
    legend.position = "none",
    axis.text.x = element_text(
      angle = 45,
      hjust = 1
    )
  )

# 17. SCATTERPLOT ------------------------------------------

gg_scatter <- ggplot(
  scatter_data,
  aes(
    x = life_expectancy,
    y = hpi
  )
) +
  
  geom_point(
    aes(color = "Country"),
    size = 2
  ) +
  
  geom_smooth(
    aes(
      color = "Linear trend",
      linetype = "Linear trend"
    ),
    method = "lm",
    formula = y ~ x,
    se = FALSE,
    linewidth = 0.9
  ) +
  
  scale_color_manual(
    values = c(
      "Country" = muted,
      "Linear trend" = navy
    )
  ) +
  
  scale_linetype_manual(
    values = c(
      "Linear trend" = "dashed"
    )
  ) +
  
  labs(
    title = "Life Expectancy and HPI, 2025",
    x = "Life expectancy (years)",
    y = "Happy Planet Index (score)",
    caption = source_note
  ) +
  
  theme_mine()

# 18. SAVE ALL GGPLOT2 CHARTS ------------------------------

gg_plots <- list(
  histogram = gg_histogram,
  vertical_bar = gg_vertical,
  horizontal_bar = gg_horizontal,
  pie = gg_pie,
  boxplot = gg_boxplot,
  scatterplot = gg_scatter
)

for (nm in names(gg_plots)) {
  
  ggsave(
    filename = file.path(
      fig_dir, paste0("gg_", nm, ".png")
    ),
    plot = gg_plots[[nm]],
    width = 9,
    height = 6,
    units = "in",
    dpi = 200,
    bg = background
  )
}

# ==========================================================
# PART 3 - OUTPUT FORMATS
# Scatterplot exported at 6.5 x 4 inches
# Raster resolution: 300 DPI
# ==========================================================

w <- 6.5
h <- 4
dpi <- 300

# 19. BASE R EXPORTS ---------------------------------------

pdf(
  file.path(export_dir, "base_scatter.pdf"),
  width = w,
  height = h
)
base_scatter()
dev.off()

svg(
  file.path(export_dir, "base_scatter.svg"),
  width = w,
  height = h
)
base_scatter()
dev.off()

png(
  file.path(export_dir, "base_scatter.png"),
  width = w,
  height = h,
  units = "in",
  res = dpi
)
base_scatter()
dev.off()

jpeg(
  file.path(export_dir, "base_scatter.jpg"),
  width = w,
  height = h,
  units = "in",
  res = dpi,
  quality = 95
)
base_scatter()
dev.off()

tiff(
  file.path(export_dir, "base_scatter.tiff"),
  width = w,
  height = h,
  units = "in",
  res = dpi,
  compression = "lzw"
)
base_scatter()
dev.off()

bmp(
  file.path(export_dir, "base_scatter.bmp"),
  width = w,
  height = h,
  units = "in",
  res = dpi
)
base_scatter()
dev.off()

# 20. GGPLOT2 EXPORTS --------------------------------------

formats <- c(
  "pdf", "svg", "png",
  "jpg", "tiff", "bmp"
)

for (ext in formats) {
  
  ggsave(
    filename = file.path(
      export_dir,
      paste0("gg_scatter.", ext)
    ),
    plot = gg_scatter,
    width = w,
    height = h,
    units = "in",
    dpi = dpi,
    bg = background
  )
}

# 21. FILE FORMAT COMPARISON -------------------------------

format_table <- data.frame(
  
  Format = toupper(formats),
  
  Type = c(
    "Vector", "Vector",
    "Raster", "Raster",
    "Raster", "Raster"
  ),
  
  Base_R_KB = round(
    file.size(
      file.path(
        export_dir,
        paste0("base_scatter.", formats)
      )
    ) / 1024,
    2
  ),
  
  ggplot2_KB = round(
    file.size(
      file.path(
        export_dir,
        paste0("gg_scatter.", formats)
      )
    ) / 1024,
    2
  ),
  
  Compression = c(
    "Lossless",
    "Lossless",
    "Lossless",
    "Lossy",
    "Lossless for these exports",
    "Lossless"
  ),
  
  Transparency = c(
    "Yes", "Yes",
    "Yes", "No",
    "Supported by format",
    "Limited"
  )
)

write.csv(
  format_table,
  "assignment05/format_comparison.csv",
  row.names = FALSE
)

print(format_table)

# 22. VERIFICATION -----------------------------------------

cat("\nCountry records:", nrow(hpi_data), "\n")

cat(
  "Visualization files:",
  length(list.files(fig_dir, pattern = "\\.png$")),
  "\n"
)

cat(
  "Exported files:",
  length(list.files(export_dir)),
  "\n"
)

cat("\nAssignment 5 graphics generation complete.\n")
# 23. FINAL EXPORT CORRECTIONS -----------------------------

# SVG compatibility workaround
svg_path <- file.path(export_dir, "base_scatter.svg")

if (!file.exists(svg_path) ||
    is.na(file.size(svg_path)) ||
    file.size(svg_path) == 0) {
  
  svglite::svglite(
    svg_path,
    width = 6.5,
    height = 4
  )
  
  base_scatter()
  dev.off()
}

# Correct the scatterplot legend
gg_scatter <- gg_scatter +
  guides(
    linetype = "none",
    color = guide_legend(
      override.aes = list(
        shape = c(19, NA),
        linetype = c(0, 2)
      )
    )
  )

gg_plots$scatterplot <- gg_scatter

# Save corrected visualization
ggsave(
  "assignment05/figures/gg_scatterplot.png",
  plot = gg_scatter,
  width = 9,
  height = 6,
  units = "in",
  dpi = 200,
  bg = background
)

# Save corrected exports
for (ext in formats) {
  ggsave(
    filename = file.path(
      export_dir,
      paste0("gg_scatter.", ext)
    ),
    plot = gg_scatter,
    width = 6.5,
    height = 4,
    units = "in",
    dpi = 300,
    bg = background
  )
}

# Update file sizes
format_table$Base_R_KB <- round(
  file.size(
    file.path(
      export_dir,
      paste0("base_scatter.", formats)
    )
  ) / 1024,
  2
)

format_table$ggplot2_KB <- round(
  file.size(
    file.path(
      export_dir,
      paste0("gg_scatter.", formats)
    )
  ) / 1024,
  2
)

write.csv(
  format_table,
  "assignment05/format_comparison.csv",
  row.names = FALSE
)

print(format_table)

stopifnot(!anyNA(format_table))

cat("\nAll assignment exports verified.\n")