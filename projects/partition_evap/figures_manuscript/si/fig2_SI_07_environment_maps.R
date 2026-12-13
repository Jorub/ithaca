# Figure 2 SI 07: environmental reference maps ----
library(data.table)
library(sf)
library(stars)
library(raster)
library(ggplot2)
library(ggpubr)
library(dplyr)

source("source/partition_evap_analysis.R")
source("source/partition_evap_graphics.R")
source("projects/partition_evap/figures_manuscript/source/manuscript_io.R", local = TRUE)

source("source/geo_functions.R", local = TRUE)
source("source/graphics.R", local = TRUE)

# Configuration ----
paths <- manuscript_paths()
biome_colours <- c(colset_biome, basin_biome_colours[c("T. Forests", "T/S Forests")])
# Data ----
evap_mask <- readRDS(paste0(PATH_SAVE_PARTITION_EVAP, "evap_masks.rds"))
levels(evap_mask$land_cover_short_class) <- c("Barren", "Croplands", "Forests", "Grasslands", "Other", "Savannas",
                                              "Shrublands", "Snow/Ice", "Water" )
# Figures ----

## biomes ----

evap_mask[, biome_short_class := as.factor(biome_short_class)]
stopifnot(all(na.omit(unique(as.character(evap_mask$biome_short_class))) %in%
                names(biome_colours)))

to_plot_dt <- evap_mask[, .(lon, lat, biome_short_class,
                                              value = as.numeric(biome_short_class))
]

problem_to_val <- unique(
  to_plot_dt[, .(value, biome_short_class)]
)

to_plot_stars <- to_plot_dt[, .(lon, lat, value)] %>%
  rasterFromXYZ(res = c(0.25, 0.25),
                crs = "+proj=longlat +datum=WGS84 +no_defs") %>%
  st_as_stars()

vals <- as.vector(to_plot_stars$value)

rel_vals <- problem_to_val[
  data.table(value = vals),
  on = "value",
  biome_short_class
]

biome_levels <- unique(evap_mask$biome_short_class)

to_plot_stars$biome_short_class <- array(
  factor(
    rel_vals,
    levels = biome_levels
  ),
  dim = dim(to_plot_stars$value)
)

fig_biome_short_class <- ggplot() +
  geom_stars(data = to_plot_stars, aes(color = biome_short_class, fill = biome_short_class)) +
  geom_sf(data = world_no_antarctica, fill = NA, color = "gray35") +
  scale_fill_manual(values = biome_colours, na.value = "transparent", na.translate = FALSE) +
  scale_color_manual(values = biome_colours, na.value = "transparent",
                     na.translate = FALSE, guide = "none") +
  labs(x = NULL, y = NULL, fill = "") +
  coord_sf(ylim = c(-70, 90), expand = F)+
  scale_y_continuous(breaks = seq(-60, 60, 30)) +
  ggtitle("Biome")+
  theme_map_SI

### gg----

## landcover ----

to_plot_sf <- evap_mask[, .(lon, lat, land_cover_short_class)
][, value := as.numeric(land_cover_short_class)]
mask_to_val <- unique(to_plot_sf[,(.(land_cover_short_class = land_cover_short_class, value = value))])

to_plot_sf <- to_plot_sf[, .(lon, lat, value)] %>%
  rasterFromXYZ(res = c(0.25, 0.25),
                crs = "+proj=longlat +datum=WGS84 +no_defs") %>%
  st_as_stars() %>% st_as_sf()

to_plot_sf <- merge(to_plot_sf, mask_to_val, by = "value", all = T)

fig_landcover <- ggplot(to_plot_sf) +
  geom_sf(aes(color = land_cover_short_class, fill = land_cover_short_class)) +
  geom_sf(data = world_no_antarctica, fill = NA, color = "gray35") +
  scale_fill_manual(values = colset_land_cover_short) +
  scale_color_manual(values = colset_land_cover_short,
                     guide = "none") +
  labs(x = NULL, y = NULL, fill = "") +
  coord_sf(ylim = c(-70, 90), expand = F)+
  scale_y_continuous(breaks = seq(-60, 60, 30)) +
  ggtitle("Landcover")+
  theme_map_SI+
  guides(fill = guide_legend(ncol = 1, byrow = TRUE))

#### gg----

## evap_quantile ----
levels(evap_mask$evap_quant) <- c("0-0.1", "0.1-0.2", "0.2-0.3", "0.3-0.4",
                                  "0.4-0.5", "0.5-0.6", "0.6-0.7", "0.7-0.8",
                                  "0.8-0.9", "0.9-1")

to_plot_sf <- evap_mask[, .(lon, lat, evap_quant)
][, value := as.numeric(evap_quant)]
to_plot_sf <- to_plot_sf[, .(lon, lat, value)] %>%
  rasterFromXYZ(res = c(0.25, 0.25),
                crs = "+proj=longlat +datum=WGS84 +no_defs") %>%
  st_as_stars() %>% st_as_sf()

to_plot_sf <- to_plot_sf %>% mutate(evap_quant =
                                      case_when(to_plot_sf$value == 1 ~ "0-0.1",
                                                to_plot_sf$value == 2 ~ "0.1-0.2",
                                                to_plot_sf$value == 3 ~ "0.2-0.3",
                                                to_plot_sf$value == 4 ~ "0.3-0.4",
                                                to_plot_sf$value == 5 ~ "0.4-0.5",
                                                to_plot_sf$value == 6 ~ "0.5-0.6",
                                                to_plot_sf$value == 7 ~ "0.6-0.7",
                                                to_plot_sf$value == 8 ~ "0.7-0.8",
                                                to_plot_sf$value == 9 ~ "0.8-0.9",
                                                to_plot_sf$value == 10 ~ "0.9-1"))

to_plot_sf$evap_quant <- factor(to_plot_sf$evap_quant,
                                levels = c("0-0.1", "0.1-0.2", "0.2-0.3", "0.3-0.4",
                                           "0.4-0.5", "0.5-0.6", "0.6-0.7", "0.7-0.8",
                                           "0.8-0.9", "0.9-1"), ordered = TRUE)
fig_evap_quant_class <- ggplot(to_plot_sf) +
  geom_sf(aes(color = evap_quant, fill = evap_quant)) +
  geom_sf(data = world_no_antarctica, fill = NA, color = "gray35") +
  scale_fill_manual(values = c(colset_prec_quant)) +
  scale_color_manual(values = c(colset_prec_quant),
                     guide = "none") +
  labs(x = NULL, y = NULL, fill = "") +
  coord_sf(ylim = c(-70, 90), expand = F)+
  scale_y_continuous(breaks = seq(-60, 60, 30)) +
  ggtitle("Evaporation quantiles")+
  theme_map_SI

### gg----

## Köppen Geiger ----

evap_mask[, KG_beck_v2 := as.factor(KG_beck_v2)]

to_plot_sf <- evap_mask[, .(lon, lat, KG_beck_v2)
][, value := as.numeric(KG_beck_v2)]

mask_to_val <- unique(to_plot_sf[,(.(KG_beck_v2 = KG_beck_v2, value = value))])

to_plot_sf <- to_plot_sf[, .(lon, lat, value)] %>%
  rasterFromXYZ(res = c(0.25, 0.25),
                crs = "+proj=longlat +datum=WGS84 +no_defs") %>%
  st_as_stars() %>% st_as_sf()

to_plot_sf <- merge(to_plot_sf, mask_to_val, by = "value", all.x = T)

fig_KG <- ggplot(to_plot_sf) +
  geom_sf(aes(color = KG_beck_v2, fill = KG_beck_v2), lwd = 0.1) +
  geom_sf(data = world_no_antarctica, fill = NA, color = "gray35") +
  scale_fill_manual(values = cols_kg) +
  scale_color_manual(values = cols_kg,
                     guide = "none") +
  labs(x = NULL, y = NULL, fill = "") +
  coord_sf(ylim = c(-70, 90), expand = F)+
  scale_y_continuous(breaks = seq(-60, 60, 30)) +
  ggtitle("K\u00f6ppen-Geiger classes")+
  theme_map_SI

### gg----

## Elevation ----
to_plot_sf <- evap_mask[, .(lon, lat, elev_class)
][, value := as.numeric(elev_class)]
mask_to_val <- unique(to_plot_sf[,(.(elev_class = elev_class, value = value))])

to_plot_sf <- to_plot_sf[, .(lon, lat, value)] %>%
  rasterFromXYZ(res = c(0.25, 0.25),
                crs = "+proj=longlat +datum=WGS84 +no_defs") %>%
  st_as_stars() %>% st_as_sf()

to_plot_sf <- merge(to_plot_sf, mask_to_val, by = "value", all = T)

fig_elev_class <- ggplot(to_plot_sf) +
  geom_sf(aes(color = elev_class, fill = elev_class)) +
  geom_sf(data = world_no_antarctica, fill = NA, color = "gray35") +
  scale_fill_manual(values = c(colset_elev_mono)) +
  scale_color_manual(values = c(colset_elev_mono),
                     guide = "none") +
  labs(x = NULL, y = NULL, fill = "") +
  coord_sf(ylim = c(-70, 90), expand = F)+
  scale_y_continuous(breaks = seq(-60, 60, 30)) +
  ggtitle("Elevation classes")+
  theme_map_SI

### gg----

panels <- list(biome = fig_biome_short_class, landcover = fig_landcover,
     et_quantiles = fig_evap_quant_class,
     koppen_geiger = fig_KG, elevation = fig_elev_class)
fig_environments <- ggarrange(plotlist = panels, ncol = 2, nrow = 3,
                              labels = letters[1:5], align = "hv", font.label = list(size = 14 * manuscript_font_scale, face = "bold"))
save_manuscript_figure(fig_environments, file.path(paths$si, "fig2_SI_07_environment_maps"),
                       c(figure_widths, 30))
