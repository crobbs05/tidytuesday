# tidytuesday
# dataset: Filming Locations
# year: 2026
# week: 47
# by: Chauncey Robbs


# add necessary packages
library(tidyverse)
library(ggridges)
library(ggthemes)
library(ggrepel)
library(showtext)
library(scales)
library(ggtext)
library(ggforce)
library(gt)
library(sf)
library(showtext)
library(packcircles)
library(patchwork)
library(janitor)
library(glue)
library(skimr)
library(ggtext)
library(tigris)
library(waffle)
library(MetBrewer)
library(voronoiTreemap)
library(treemap)
library(treemapify)
library(zoo)
library(ragg)
library(shadowtext)
library(ggview)
library(styler)


#### Add Data ####
locations <- readr::read_csv("https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-11-24/locations.csv")

production_locations <- readr::read_csv("https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-11-24/production_locations.csv")
productions <- readr::read_csv("https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-11-24/productions.csv")

#### Create US Film Dataset ####
us_film_dataset <- left_join(x = productions, y = production_locations, by = "production_id", multiple = "any", keep = TRUE) |>
  left_join(y = locations, by = "location_id") |>
  filter(country == "United States")


us_city_film_locations <- us_film_dataset |>
  filter(category == "city") |>
  group_by(name, category, year, longitude, latitude) |>
  count(name = "total") |>
  mutate(decade = (year %/% 10) * 10) |>
  select(name, category, year, decade, total, everything())


# convert to spatial object to find state where each city if located#
cities_sf <- us_city_film_locations |>
  st_as_sf(coords = c("longitude", "latitude"), crs = 4326, remove = FALSE)


# review decades spatially#
plot(cities_sf["decade"])


# Build a state + region lookup table from base R
state_lookup <- tibble(
  state_abb = state.abb,
  state_name = state.name,
  region = as.character(state.region),
  division = as.character(state.division)
)


# get spatial data for states for join with film cities by US regions#
us_states <- states() |>
  left_join(y = state_lookup, by = join_by(STUSPS == state_abb)) |>
  st_transform(st_crs(cities_sf))


film_cities_by_us_regions <- st_join(cities_sf, us_states, join = st_intersects) |>
  mutate(
    state_name = if_else(NAME == "District of Columbia", "District of Columbia", state_name),
    region = if_else(NAME == "District of Columbia", "South", region),
    division = if_else(NAME == "District of Columbia", "South Atlantic", division)
  ) |>
  st_drop_geometry() |>
  filter(!STUSPS %in% c("PR", "VI"))


top_production_cities_by_region <-
  film_cities_by_us_regions |>
  filter(year >= 1970, year <= 2025) |>
  count(region, decade, name, name = "total") |>
  group_by(region, decade) |>
  slice_max(order_by = total, n = 1, with_ties = FALSE)


# aggregating films by state
films_by_state <- film_cities_by_us_regions |>
  summarise(total = n(), .by = NAME) |>
  arrange(-total)


# aggregating films by region
films_by_region_and_decade <- film_cities_by_us_regions |>
  filter(year >= 1970 & year <= 2025) |>
  summarise(total = n(), .by = c(region, decade)) |>
  arrange(-total) |>
  mutate(region = factor(region, levels = c("Northeast", "North Central", "South", "West")))

mean_films_by_region_and_year <- film_cities_by_us_regions |>
  filter(year >= 1970 & year <= 2025) |>
  summarise(mean = round(mean(total), 2), .by = c(region, year)) |>
  arrange(-mean) |>
  mutate(region = factor(region, levels = c("Northeast", "North Central", "South", "West")))

point_offset <- 3

annotations_1970 <- data.frame(
    decade = 1970, # Change to "1970" if decade is a character/factor column
    region = "West")

# graphic for line chart#
final_plot <- films_by_region_and_decade |>
  ggplot(mapping = aes(x = region, y = total, fill = region, color = region,  group = decade)) +
  geom_col( width = .65, linewidth = 0) +
  #geom_point(aes(y = total+point_offset), size = 5, stroke = .25, alpha = 1) +
  geom_point(aes(y = total+point_offset), size = 6.5, stroke = 1.0, shape =21,colour = "#f0f0f0",) +
  geom_text(aes(label = sprintf("%02d",total)),
    colour = "#f0f0f0", family = "Rockwell", fontface = "bold", size = 2.75, hjust = 0,
    vjust = 0.5
  ) +
  geom_text(
    data = top_production_cities_by_region, mapping = aes(
      x = region, y = 0,
      label = paste0(name, " - ", total)
    ), color = "#282828", size = 3.2,
    vjust = 3.15, hjust = 0, family = "Rockwell"
  ) +
    
    # Annotation 1: To the right of the "24" circle in 1970
    geom_text(
        data = annotations_1970,
        mapping = aes(x = region, y = 24 + point_offset +32.75, label = "Film Productions"),
        inherit.aes = FALSE,
        color = "#555555",
        family = "Rockwell",
        fontface = "italic",
        size = 2.8,
        hjust = 0,
        vjust = 0.5
    ) +
    
    # Annotation 2: To the right of "Los Angeles - 5" in 1970
    geom_text(
        data = annotations_1970,
        mapping = aes(x = region, y = 50.75, label = "(Top City Location)"),
        inherit.aes = FALSE,
        color = "#555555",
        family = "Rockwell",
        fontface = "italic",
        size = 2.8,
        hjust = 0,
        vjust = 3.5 # Matches the exact vertical drop of "Los Angeles - 5"
    ) +
    
 
  facet_wrap(~decade, nrow = 2, scales = "fixed") +
  theme_fivethirtyeight() +
  theme(panel.grid.major = element_blank(), panel.background = element_blank()) +
  # remove y axis text#
  theme(axis.text.x = element_blank()) +
  scale_fill_manual(values = c(
    "Northeast" = "#d7263d", "North Central" = "#f46036",
    "South" = "#2e294e", "West" = "#1b998b"
  )) +
  scale_color_manual(values = c(
    "Northeast" = "#d7263d", "North Central" = "#f46036",
    "South" = "#2e294e", "West" = "#1b998b")) +
  theme(panel.spacing.x = unit(1.0, "lines")) +
  theme(legend.position = "none") +
  theme(plot.margin = margin(t = 5, r = 15, b = 5, l = 5)) +
  theme(strip.text = element_text(size = 12,family = "Rockwell",face = "bold",colour = "#282828"))+
  theme(strip.background = element_blank())+
  scale_y_continuous(expand = expansion(mult = c(0, 0.12)))+
  coord_flip(expand = TRUE, clip = "off")


final_plot + canvas(
  width = 7.5,
  height = 5,
  units = "in",
  dpi = 600
)


save_ggplot(
  file = "City_Film_Production_by_US_Region.png", plot = final_plot,
  width = 8, height = 5, units = "in", dpi = 600
)
