# ==========================================================
# EPPS 6356 - Data Visualization
# Assignment 3: Part 5 - Pre-Hackathon
# Daily COVID-19 Deaths in Europe
# Data Source: Our World in Data
# ==========================================================

# Create required folders if they do not exist
dir.create(
  "assignment3_files/data",
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  "assignment3_files/images",
  recursive = TRUE,
  showWarnings = FALSE
)

# Define the dataset location
data_path <- "assignment3_files/data/owid-covid-data.csv"

# Download the dataset only if it is unavailable locally
if (!file.exists(data_path)) {
  
  options(timeout = 600)
  
  url <- paste0(
    "https://raw.githubusercontent.com/owid/covid-19-data/",
    "master/public/data/owid-covid-data.csv"
  )
  
  download.file(
    url,
    destfile = data_path,
    mode = "wb"
  )
}

# Load the COVID-19 dataset
owidall <- read.csv(data_path)

# Remove aggregate observations
owidall <- owidall[
  !grepl("^OWID", owidall$iso_code),
]

# Select European countries
owideu <- subset(
  owidall,
  continent == "Europe"
)

# Convert dates into R Date format
owideu$date <- as.Date(owideu$date)

# Restrict observations to the target chart's period
# Remove missing values and negative reporting corrections
covid_target <- subset(
  owideu,
  date >= as.Date("2020-01-01") &
    date <= as.Date("2023-08-31") &
    !is.na(new_deaths) &
    new_deaths >= 0
)

# Define monthly axis intervals
monthly_dates <- seq(
  as.Date("2020-01-01"),
  as.Date("2023-08-01"),
  by = "month"
)

# Function to identify a country's highest recorded
# observation within a specified date range
select_peak <- function(country, start, end) {
  
  d <- subset(
    covid_target,
    location == country &
      date >= as.Date(start) &
      date <= as.Date(end)
  )
  
  stopifnot(nrow(d) > 0)
  
  d[which.max(d$new_deaths), ]
}

# Select six observations corresponding approximately
# to the annotations in the professor's target chart
label_data <- rbind(
  
  select_peak(
    "Spain", "2020-03-01", "2020-04-30"
  ),
  
  select_peak(
    "Spain", "2020-05-01", "2020-06-30"
  ),
  
  select_peak(
    "Germany", "2020-11-01", "2021-02-28"
  ),
  
  select_peak(
    "Ukraine", "2021-10-01", "2021-12-31"
  ),
  
  select_peak(
    "Germany", "2022-11-01", "2023-02-28"
  ),
  
  select_peak(
    "Italy", "2023-08-01", "2023-08-31"
  )
)

# Define the plotting function
draw_covid <- function() {
  
  # Save existing graphical settings
  old_par <- par(no.readonly = TRUE)
  
  on.exit(par(old_par))
  
  # Configure serif typography and chart margins
  par(
    mfrow = c(1, 1),
    family = "serif",
    mar = c(6, 5, 2, 3),
    las = 1,
    mgp = c(3, 1, 0)
  )
  
  # Draw the scatterplot
  plot(
    covid_target$date,
    covid_target$new_deaths,
    
    type = "p",
    pch = 16,
    cex = 0.45,
    
    col = "#E7298A",
    
    xaxt = "n",
    yaxt = "n",
    
    xlab = "",
    ylab = "COVID Deaths in Europe (Daily)",
    
    xlim = as.Date(
      c("2020-01-01", "2023-08-31")
    ),
    
    ylim = c(
      0,
      max(covid_target$new_deaths) * 1.08
    ),
    
    bty = "o"
  )
  
  # Add vertically rotated monthly date labels
  axis.Date(
    side = 1,
    at = monthly_dates,
    format = "%Y-%m",
    las = 2,
    cex.axis = 0.65
  )
  
  # Add vertical axis labels
  axis(
    side = 2,
    at = pretty(
      c(0, max(covid_target$new_deaths)),
      n = 6
    ),
    las = 2,
    cex.axis = 0.85
  )
  
  # Add the horizontal axis title
  mtext(
    "Date",
    side = 1,
    line = 4.5,
    cex = 1
  )
  
  # Add the six country annotations
  text(
    label_data$date,
    label_data$new_deaths,
    labels = label_data$location,
    
    pos = c(4, 4, 4, 4, 4, 2),
    
    offset = 0.4,
    cex = 0.75,
    col = "gray20"
  )
}

# Export the chart as a high-resolution PNG
png(
  filename = "assignment3_files/images/covid_europe.png",
  width = 2200,
  height = 1800,
  res = 200,
  bg = "white"
)

draw_covid()

dev.off()

# Display the completed visualization in RStudio
draw_covid()

# Print the selected country annotations
cat("\nSelected Country Annotations:\n")

print(
  label_data[
    , c("location", "date", "new_deaths")
  ],
  row.names = FALSE
)

# Print dataset information
cat("\nTotal observations:", nrow(covid_target), "\n")

cat(
  "Number of countries:",
  length(unique(covid_target$location)),
  "\n"
)

cat(
  "Maximum reported deaths:",
  max(covid_target$new_deaths),
  "\n"
)

# Verify that the visualization was saved
cat(
  "Image successfully saved:",
  file.exists(
    "assignment3_files/images/covid_europe.png"
  ),
  "\n"
)

# ==========================================================
# End of Script
# ==========================================================