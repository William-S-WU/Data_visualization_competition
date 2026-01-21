library(ggplot2)
library(sf)
library(readxl)
library(tidyr)
library(magick)

# Set working directory
current_directory <- getwd()
print(current_directory)
setwd() #removed for privacy

# Load world shapefile
world <- st_as_sf(maps::map('world', plot = FALSE, fill = TRUE))

# Load your data
scores <- read_excel('Life Expectancy Trends by Country and Region Upload.xlsx')

# Check the structure of scores to ensure proper column names
print(names(scores))


# Reshape the data into a long format
scores_long <- gather(scores, key = "Year", value = "Score", -`Country Name`)

###########################################################################

# Ensure column is numeric
scores_long$Score <- as.numeric(scores_long$Score)

# Find the minimum and maximum values of the 'Score' column, excluding NA values
min_score <- min(scores_long$Score, na.rm = TRUE)
max_score <- max(scores_long$Score, na.rm = TRUE)

# Print the results
print(paste("Minimum Score:", min_score))
print(paste("Maximum Score:", max_score))

###########################################################################

# Verify conversion and the structure of the data
str(scores_long)

# Merge shapefile with scores data
world_merged <- merge(world, scores_long, by.x = 'ID', by.y = 'Country Name', all.x = TRUE)

# Function to generate and save plots for each year
plot_year <- function(year) {
  data_for_year <- subset(world_merged, Year == year)
  p <- ggplot(data = data_for_year) +
    geom_sf(aes(fill = Score)) +
    #scale_fill_gradient(low = "red", high = "blue", limits = c(min_score, max_score), na.value = "grey") +
    scale_fill_viridis_c(option = "viridis", direction = -1, limits = c(min_score, max_score), na.value = "grey") +
    theme_minimal() +
    labs(title = paste("World Map of Life Expectancy by Country for Year", year),
         fill = "Life Expectancy") +
    theme(
      plot.title = element_text(hjust = 0.5),
      panel.background = element_rect(fill = "white", color = NA),
      plot.background = element_rect(fill = "white", color = NA),
      legend.background = element_rect(fill = "white", color = NA)
    )
  ggsave(filename = paste0("world_map_", year, ".png"), plot = p, width = 10, height = 7)
  print(p)  # Print plot to view in the console
}

# Generate & Save plots for all years from 1960 to 2022
for (year in 1960:2023) {
  plot_year(as.character(year))
}

# Example plot for one specific year (2020)
plot_2020 <- plot_year('2020')
print(plot_2020)

# Create a GIF from the saved plots
images <- list.files(pattern = "world_map_\\d{4}.png", full.names = TRUE)
gif <- image_read(images) %>%
  image_join() %>%
  image_animate(fps = 2) %>%  # Adjust fps to control the speed of the animation
  image_write("world_maps.gif")


