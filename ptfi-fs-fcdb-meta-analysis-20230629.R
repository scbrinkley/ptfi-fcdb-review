# Install required packages if not already installed
install.packages(c("ggplot2", "maps", "tidyverse", "readxl", "tidytext","mapproj"))

# Load required libraries
library(ggplot2)
library(maps)
library(tidyverse)
library(readxl)
library(tidytext)
library(mapproj)

# Read the spreadsheet data
# Replace "path_to_spreadsheet" with the actual path to your spreadsheet file
data <- read_excel("D:/ptfi/ptfi-data/ptfi-fs-FCDBs-Databases-20230626.xlsx")

#Create a lookup table or mapping that associates each continent's ISO code with a list of countries
#Next steps: Add actual counties because this is just an example...
#Also related: Need to address "global", "worldwide", and similar...
continent_mapping <- data.frame(
  Continent_ISO = c("AF", "AS", "EU", "NA", "OC", "SA"),
  Continent = c("Africa", "Asia", "Europe", "North America", "Oceania", "South America"),
  Country = c(
    "Algeria, Nigeria, South Africa",
    "China, India, Japan",
    "France, Germany, Italy",
    "Canada, United States, Mexico",
    "Australia, New Zealand",
    "Brazil, Argentina"
  )
)

# Function to replace ISO codes with country names
replace_iso_with_country <- function(iso_code) {
  countries <- continent_mapping$Country[continent_mapping$Continent_ISO == iso_code]
  if (length(countries) > 0) {
    return(countries)
  } else {
    return(iso_code)
  }
}

# Replace ISO codes with country names in the "Countries Included in the DB" column
data$"Countries Included in the DB" <- sapply(data$"Countries Included in the DB", function(iso) {
  iso_codes <- strsplit(iso, ", ")[[1]]
  country_list <- unlist(lapply(iso_codes, replace_iso_with_country))
  paste(country_list, collapse = ", ")
})

# Split rows with multiple countries
data_split <- data %>%
  separate_rows("Countries Included in the DB", sep = ",") %>%
  rename(CountriesIncluded = "Countries Included in the DB")

# Trim leading and trailing whitespace from a specific column
data_split$CountriesIncluded <- trimws(data_split$CountriesIncluded)

# Calculate feature count by "Countries Included in the DB"
feature_count <- data_split %>%
  group_by(CountriesIncluded) %>%
  summarise(count = n())

# Load the map data
world_map <- map_data("world")

# Merge the dataset with the map data
merged_data <- merge(world_map, feature_count, by.x = "region", by.y = "CountriesIncluded", all.x = TRUE)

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
  labs(title = "Database Features by Countries Included in the DB")

# Save the plot as an image (optional)
ggsave("world_map.png", width = 10, height = 6, dpi = 300)
