# Pleurothallidinae of Colombia - Elevation Analysis

library(tidyverse)
library(lubridate)
library(scales)
library(viridis)
library(elevatr)
library(sf)
library(ggridges)
library(patchwork)

theme_set(theme_minimal(base_size = 12) +
            theme(plot.title = element_text(face = "bold", size = 14),
                  plot.subtitle = element_text(size = 10, color = "gray40"),
                  plot.caption = element_text(size = 8, color = "gray50", hjust = 0),
                  legend.position = "right",
                  panel.grid.minor = element_blank()))

df <- read_csv("Pleurothallidinae_Colombia.csv", 
               show_col_types = FALSE) %>%
  mutate(
    date = ymd(observed_on),
    genus = str_trim(taxon_genus_name),
    species = str_trim(scientific_name)
  ) %>%
  filter(!is.na(genus), genus != "", !is.na(latitude), !is.na(longitude))

top_genera <- df %>%
  count(genus, sort = TRUE) %>%
  filter(n >= 50) %>%
  slice_head(n = 15) %>%
  pull(genus)

df_coords <- df %>%
  select(latitude, longitude, genus, species) %>%
  distinct(latitude, longitude, .keep_all = TRUE)

coords_backup <- df_coords %>%
  select(latitude, longitude)

df_elevation <- df_coords %>%
  st_as_sf(coords = c("longitude", "latitude"), crs = 4326) %>%
  get_elev_point(src = "aws", z = 9) %>%
  st_drop_geometry() %>%
  rename(elevation_m = elevation) %>%
  bind_cols(coords_backup)

df <- df %>%
  left_join(
    df_elevation %>% select(latitude, longitude, elevation_m),
    by = c("latitude", "longitude")
  ) %>%
  filter(!is.na(elevation_m), elevation_m >= 0, elevation_m <= 6000)

genus_elevation_stats <- df %>%
  filter(genus %in% top_genera) %>%
  group_by(genus) %>%
  summarise(
    n_obs = n(),
    median_elev = median(elevation_m),
    mean_elev = mean(elevation_m),
    sd_elev = sd(elevation_m),
    min_elev = min(elevation_m),
    max_elev = max(elevation_m),
    q25 = quantile(elevation_m, 0.25),
    q75 = quantile(elevation_m, 0.75),
    .groups = "drop"
  ) %>%
  arrange(desc(median_elev))

# Elevational ranges with IQR
p1 <- genus_elevation_stats %>%
  mutate(genus = fct_reorder(genus, median_elev)) %>%
  ggplot(aes(x = median_elev, y = genus)) +
  geom_segment(aes(x = min_elev, xend = max_elev, 
                   y = genus, yend = genus),
               color = "gray60", size = 0.5, alpha = 0.6) +
  geom_errorbarh(aes(xmin = q25, xmax = q75), 
                 height = 0.4, size = 1.5, alpha = 0.8, color = "#1565C0") +
  geom_point(aes(size = n_obs, fill = median_elev), 
             shape = 21, color = "white", stroke = 1) +
  scale_fill_viridis(option = "mako", name = "Median\nElevation (m)",
                     labels = scales::comma) +
  scale_size_continuous(name = "Number of\nObservations", 
                        range = c(4, 12),
                        labels = scales::comma) +
  scale_x_continuous(labels = scales::comma, 
                     breaks = seq(0, 4000, 500)) +
  labs(
    title = "Elevational Ranges of Pleurothallidinae Genera in Colombia",
    subtitle = "Lines show min-max range | Thick bars show interquartile range (25th-75th) | Points show median",
    x = "Elevation (meters above sea level)",
    y = NULL,
    caption = "Genera ordered by median elevation. Elevation data from AWS Terrain Tiles."
  ) +
  theme(panel.grid.major.x = element_line(color = "gray90"))

# Elevation density distributions
p2 <- df %>%
  filter(genus %in% top_genera) %>%
  mutate(genus = factor(genus, levels = genus_elevation_stats$genus)) %>%
  ggplot(aes(x = elevation_m, y = genus, fill = stat(x))) +
  geom_density_ridges_gradient(scale = 3, rel_min_height = 0.01, 
                               alpha = 0.85, color = "white", size = 0.5) +
  scale_fill_viridis(option = "turbo", name = "Elevation (m)") +
  scale_x_continuous(labels = scales::comma, 
                     breaks = seq(0, 4000, 500),
                     limits = c(0, 4000)) +
  labs(
    title = "Elevation Density Distributions by Genus",
    subtitle = "Distribution shapes reveal habitat specialization patterns",
    x = "Elevation (meters above sea level)",
    y = NULL,
    caption = "Some genera show narrow peaks (specialists), others show broad distributions (generalists)"
  ) +
  theme(legend.position = "none")

# Elevation zones heatmap
df_zones <- df %>%
  filter(genus %in% top_genera) %>%
  mutate(
    elev_zone = case_when(
      elevation_m < 1000 ~ "Lowland (0-1000m)",
      elevation_m < 2000 ~ "Submontane (1000-2000m)",
      elevation_m < 3000 ~ "Montane (2000-3000m)",
      elevation_m < 3500 ~ "High Montane (3000-3500m)",
      TRUE ~ "Páramo (>3500m)"
    ),
    elev_zone = factor(elev_zone, levels = c(
      "Lowland (0-1000m)", 
      "Submontane (1000-2000m)",
      "Montane (2000-3000m)", 
      "High Montane (3000-3500m)",
      "Páramo (>3500m)"
    ))
  )

p3 <- df_zones %>%
  count(genus, elev_zone) %>%
  group_by(genus) %>%
  mutate(prop = n / sum(n)) %>%
  ggplot(aes(x = elev_zone, y = genus, fill = prop)) +
  geom_tile(color = "white", size = 1) +
  geom_text(aes(label = scales::percent(prop, accuracy = 1)), 
            size = 3, fontface = "bold", color = "white") +
  scale_fill_viridis(option = "plasma", name = "Proportion\nof Obs.",
                     labels = scales::percent) +
  labs(
    title = "Distribution Across Elevation Zones",
    subtitle = "Proportion of observations in each elevational zone by genus",
    x = NULL,
    y = NULL,
    caption = "Darker colors = higher proportion of observations in that zone"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        axis.text.y = element_text(face = "italic"))

# Elevation vs latitude
p4 <- df %>%
  filter(genus %in% top_genera[1:8]) %>%
  ggplot(aes(x = latitude, y = elevation_m, color = genus)) +
  geom_point(alpha = 0.4, size = 1.5) +
  geom_smooth(method = "loess", se = FALSE, size = 1.2) +
  scale_color_viridis_d(option = "viridis", name = "Genus") +
  scale_y_continuous(labels = scales::comma) +
  labs(
    title = "Elevational Distribution Across Latitude",
    subtitle = "Trends reveal whether genera shift elevation with latitude (top 8 genera shown)",
    x = "Latitude",
    y = "Elevation (meters)",
    caption = "Lines show LOESS smoothed trends. Northern regions may have different elevational optima."
  ) +
  theme(legend.position = "right")

# Elevation boxplots
p5 <- df %>%
  filter(genus %in% top_genera) %>%
  mutate(genus = factor(genus, levels = genus_elevation_stats$genus)) %>%
  ggplot(aes(x = elevation_m, y = genus, fill = genus)) +
  geom_boxplot(alpha = 0.7, outlier.alpha = 0.3, outlier.size = 1) +
  scale_fill_viridis_d(option = "rocket", direction = -1) +
  scale_x_continuous(labels = scales::comma) +
  labs(
    title = "Elevation Distribution Boxplots",
    subtitle = "Box shows IQR, line shows median, points show outliers",
    x = "Elevation (meters above sea level)",
    y = NULL
  ) +
  theme(legend.position = "none",
        axis.text.y = element_text(face = "italic"))

# Specialist vs generalist analysis
specialization <- genus_elevation_stats %>%
  mutate(
    cv = sd_elev / mean_elev,
    elev_range = max_elev - min_elev,
    type = case_when(
      cv < 0.3 ~ "Specialist",
      cv < 0.5 ~ "Moderate",
      TRUE ~ "Generalist"
    )
  )

p6 <- specialization %>%
  ggplot(aes(x = median_elev, y = elev_range)) +
  geom_point(aes(size = n_obs, fill = type), 
             shape = 21, color = "white", stroke = 1, alpha = 0.8) +
  geom_text(aes(label = genus), 
            size = 3, fontface = "italic",
            vjust = -0.5, check_overlap = TRUE) +
  scale_fill_manual(
    values = c("Specialist" = "#D32F2F", 
               "Moderate" = "#FFA726", 
               "Generalist" = "#388E3C"),
    name = "Niche Breadth"
  ) +
  scale_size_continuous(name = "Observations", 
                        range = c(3, 15),
                        labels = scales::comma) +
  scale_x_continuous(labels = scales::comma) +
  scale_y_continuous(labels = scales::comma) +
  labs(
    title = "Elevational Niche Breadth Analysis",
    subtitle = "Elevation range vs. median elevation reveals specialists and generalists",
    x = "Median Elevation (meters)",
    y = "Elevational Range (max - min, meters)",
    caption = "Specialist: Low coefficient of variation | Generalist: High CV and broad range"
  )

dir.create("elevation_analysis", showWarnings = FALSE)

ggsave("elevation_analysis/01_elevation_ranges_IQR.png", p1, 
       width = 12, height = 9, dpi = 300, bg = "white")
ggsave("elevation_analysis/02_elevation_density_ridges.png", p2, 
       width = 12, height = 9, dpi = 300, bg = "white")
ggsave("elevation_analysis/03_elevation_zones_heatmap.png", p3, 
       width = 11, height = 9, dpi = 300, bg = "white")
ggsave("elevation_analysis/04_elevation_vs_latitude.png", p4, 
       width = 12, height = 8, dpi = 300, bg = "white")
ggsave("elevation_analysis/05_elevation_boxplots.png", p5, 
       width = 12, height = 9, dpi = 300, bg = "white")
ggsave("elevation_analysis/06_niche_breadth_analysis.png", p6, 
       width = 12, height = 8, dpi = 300, bg = "white")

dashboard <- (p1 | p2) / (p3 | p6)
ggsave("elevation_analysis/00_elevation_dashboard.png", dashboard, 
       width = 18, height = 14, dpi = 300, bg = "white")

write_csv(genus_elevation_stats, 
          "elevation_analysis/genus_elevation_statistics.csv")