# Install required packages if not already installed
install.packages(c("ggplot2", "maps", "tidyverse", "readxl", "tidytext"))

# Load required libraries
library(ggplot2)
library(maps)
library(tidyverse)
library(readxl)
library(tidytext)

# Read the spreadsheet data
# Replace "path_to_spreadsheet" with the actual path to your spreadsheet file
data <- read_excel("D:/ptfi/ptfi-data/ptfi-fs-FCDBs-Databases-20230626.xlsx")

# Split rows with multiple countries
data_split <- data %>%
  separate_rows("Countries Included in the DB", sep = ",")

# Trim leading and trailing whitespace from a specific column
data_split$"Countries Included in the DB" <- trimws(data_split$"Countries Included in the DB")

# Perform further operations on the data...

# Calculate feature count by country
feature_count <- data_split %>%
  group_by(country) %>%
  summarise(count = n())

# Load the map data
world_map <- map_data("world")

# Merge the dataset with the map data
merged_data <- merge(world_map, feature_count, by.x = "region", by.y = "country", all.x = TRUE)

# Create the world map plot
ggplot() +
  geom_map(data = merged_data, map = merged_data,
           aes(x = long, y = lat, map_id = region, fill = count),
           color = "white", size = 0.2) +
  expand_limits(x = world_map$long, y = world_map$lat) +
  coord_map() +
  scale_fill_gradient(low = "grey", high = "blue", name = "Feature Count") +
  theme_minimal() +
  theme(legend.position = "bottom") +
  labs(title = "Database Features by Country")

# Save the plot as an image (optional)
ggsave("world_map.png", width = 10, height = 6, dpi = 300)
