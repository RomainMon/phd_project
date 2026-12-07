#------------------------------------------------#
# Author: Romain Monassier
# Objective: Map the study area
#------------------------------------------------#

### Load packages ------
library(dplyr)
library(here)
library(terra)
library(sf)
library(data.table)
library(stringr)
library(ggplot2)
library(ggspatial)
library(ggpattern)
library(extrafont)
library(patchwork)
library(sp)
library(cowplot)
library(lemon)
library(magick)
loadfonts()


### Import rasters -------

# Land use in 2024
raster_lulc_2024 = terra::rast(here("outputs", "data", "MapBiomas", "Rasters_reclass", "raster_reclass_2024.tif"))
plot(raster_lulc_2024)

# Slope
slope_r = terra::rast(here("data", "geo", "TOPODATA", "work", "slope_bbox.tif"))
plot(slope_r)

# Altitude
topo_r = terra::rast(here("data", "geo", "TOPODATA", "work", "topo_bbox.tif"))
plot(topo_r)

### Import vectors -----

# Roads
roads = terra::vect(here("data", "geo", "OSM", "work", "Highway_OSM_clean.shp"))
roads = terra::project(roads, "EPSG:31983")
roads_sf = sf::st_as_sf(roads)
primary_roads = roads_sf %>% 
  dplyr::filter(highway == "motorway" | highway == "trunk" | highway == "primary")
plot(raster_lulc_2024, col=c("#32a65e", "#ad975a", "#519799", "#FFFFB2", "#0000FF", "#d4271e"))
plot(st_geometry(primary_roads), col="#ff3399", add=TRUE)
primary_roads = primary_roads %>%
  dplyr::mutate(road_type = dplyr::case_when(
    ref == "BR-101" ~ "BR-101",
    TRUE ~ "Main roads"
  ))

# SJ watershed
sj_watershed = terra::vect(here("data", "geo", "AMLD", "hidrografia", "Rio_Sao_Joao_Watershed.shp"))
sj_watershed = terra::project(sj_watershed, "EPSG:31983")
sj_watershed_sf = st_as_sf(sj_watershed)
sj_watershed_sf = sj_watershed_sf %>%
  dplyr::mutate(feature = "SJ watershed")

# APA mld
apa_mld = terra::vect(here("data", "geo", "MMA", "protected_areas", "ucs", "apa_mld.shp"))
apa_mld = terra::project(apa_mld, "EPSG:31983")
apa_mld_sf = st_as_sf(apa_mld)

# Poco das Antas
pda = terra::vect(here("data", "geo", "MMA", "protected_areas", "ucs", "poco_das_antas.shp"))
pda = terra::project(pda, "EPSG:31983")
pda_sf = st_as_sf(pda)

# Tres Picos
tp = terra::vect(here("data", "geo", "MMA", "protected_areas", "ucs", "tres_picos.shp"))
tp = terra::project(tp, "EPSG:31983")
tp_sf = st_as_sf(tp)

# Uniao
uniao = terra::vect(here("data", "geo", "MMA", "protected_areas", "ucs", "uniao.shp"))
uniao = terra::project(uniao, "EPSG:31983")
uniao_sf = st_as_sf(uniao)

# Combine PAs
pa_sf = dplyr::bind_rows(
  apa_mld_sf %>% dplyr::mutate(name = "São João River Basin APA"),
  pda_sf %>% dplyr::mutate(name = "Poço das Antas"),
  tp_sf %>% dplyr::mutate(name = "Três Picos"),
  uniao_sf %>% dplyr::mutate(name = "União")
)

# Brazil
brazil = terra::vect(here("data", "geo", "IBGE", "admin", "BR_Pais_2023", "BR_Pais_2023.shp"))
brazil = terra::project(brazil, "EPSG:31983")
brazil_sf = st_as_sf(brazil)
plot(sf::st_geometry(brazil_sf))

# RJ State
rj = terra::vect(here("data", "geo", "IBGE", "admin", "BR_UF_2023", "RJ_State.shp"))
rj = terra::project(rj, "EPSG:31983")
rj_sf = st_as_sf(rj)
plot(sf::st_geometry(rj_sf))

# Patches
# base_path = here::here("outputs", "data", "patches_rshifter") # REAL PATCHES
base_path = here::here("outputs", "data", "patchmetrics") # UMMP PATCHES
vect_files = list.files(base_path, pattern = "\\.gpkg$", full.names = TRUE)

# Extract years
years = stringr::str_extract(basename(vect_files), "(?<!\\d)\\d{4}(?!\\d)")
# Create a dataframe to link files and years
vector_df = data.frame(file = vect_files, year = as.numeric(years)) %>%
  dplyr::arrange(year)
# Load vectors in chronological order
patches = lapply(vector_df$file, sf::st_read)
years = vector_df$year
# Check
for (i in seq_along(patches)) {
  cat("Year", years[i], " → raster name:", basename(vector_df$file[i]), "\n")
}
names(patches) = vector_df$year # Name by year
patches_2024 = patches[['2024']]

### Crop to extent ----
# Study area (from raster)
study_area = st_as_sfc(st_bbox(raster_lulc_2024))
study_area_sf = st_as_sf(study_area)


# Crop vectors
primary_roads = sf::st_intersection(primary_roads, study_area)
sj_watershed_sf = sf::st_intersection(sj_watershed_sf, study_area)
pa_sf = sf::st_intersection(pa_sf, study_area)
patches_sf = sf::st_intersection(patches_2024, study_area)


### Map of the study area (general) -----
#### Inset map (Brazil) -------
study_centroid = sf::st_centroid(study_area)
study_coords = sf::st_coordinates(study_centroid)
# Rio de Janeiro city reference point
rio_city = st_as_sf(
  data.frame(
    x = 682994,
    y = 7465182
  ),
  coords = c("x", "y"),
  crs = st_crs(rj_sf)
)

inset_brazil = ggplot() +
  geom_sf(
    data = brazil_sf,
    fill = "white",
    color = "black",
    linewidth = 0.2
  ) +
  geom_sf(
    data = rj_sf,
    fill = "red",
    alpha = 0.6,
    color = "red",
    linewidth = 0.3
  ) +
  coord_sf(expand = FALSE) +
  theme_void() +
  theme(
    panel.background = element_rect(fill = "grey95"),
    panel.border = element_rect(
      color = "black",
      fill = NA,
      linewidth = 0.4
    )
  )

#### Inset RJ State ------
inset_rj = ggplot() +
  geom_sf(
    data = rj_sf,
    fill = "white",
    color = "black",
    linewidth = 0.3
  ) +
  
  geom_sf(
    data = study_area_sf,
    fill = "red",
    alpha = 0.4,
    color = "red",
    linewidth = 1
  ) +
  
  geom_sf(
    data = rio_city,
    color = "hotpink",
    size = 1
  ) +
  
  annotate(
    "text",
    x = 682994,
    y = 7465182,
    label = "Rio de\nJaneiro",
    size = 2.4,
    lineheight = 0.7,
    hjust = 1,
    vjust = -0.3
  ) +
  
  coord_sf(expand = FALSE) +
  theme_void(base_family = "Arial Narrow") +
  theme(
    panel.background = element_rect(fill = "grey95"),
    panel.border = element_rect(
      color = "black",
      fill = NA,
      linewidth = 0.4
    )
  )

#### Study area -----
# Raster to dataframe
lulc_df = as.data.frame(raster_lulc_2024, xy = TRUE, na.rm = TRUE)
names(lulc_df)[3] = "value"

lulc_df$value = factor(lulc_df$value,
                       levels = 1:6,
                       labels = c("Forest",
                                  "Non-forest formation",
                                  "Wetland",
                                  "Agriculture",
                                  "Water",
                                  "Built-up"))

# LULC colors
cols_lulc = c("#32a65e", "#ad975a", "#519799",
              "#D1D100", "#0000FF", "#d4271e")

# PA colors
cols_pa = c(
  "São João River Basin APA" = "black",
  "Poço das Antas" = "black",
  "Três Picos" = "black",
  "União" = "grey60"
)

# Colors for line features
line_cols = c(
  "SJ watershed" = "blue4",
  "Main roads" = "#444444",
  "BR-101" = "#ff3399"
)

# City labels
city_labels = data.frame(
  x = c(787924, 767556.0, 743430, 810147, 807201),
  y = c(7510768, 7493169.8, 7486271, 7506581, 7492918),
  label = c(
    "Casimiro de Abreu",
    "Silva Jardim",
    "Rio Bonito",
    "Rio das Ostras",
    "Cabo Frio"
  )
)

# Water labels
water_labels = data.frame(
  x = c(777438, 812467),
  y = c(7495191, 7495655),
  label = c(
    "LAKE\nJUTURNAIBA",
    "ATLANTIC\nOCEAN"
  )
)

# Plot
main = ggplot() +
  geom_raster(data = lulc_df,
              aes(x = x, y = y, fill = value)) +
  scale_fill_manual(values = cols_lulc,
                    name = "Land use") +
  
  # Protected areas parameters (alpha, spacing...)
  geom_sf_pattern(
    data = pa_sf,
    aes(pattern = name,
        pattern_color = name),
    fill = NA,
    color = NA,
    pattern_alpha = 1,
    pattern_fill = NA,
    pattern_density = 0.2,
    pattern_spacing = 0.025,
    linewidth = 0.3) +
  
  # Watershed
  geom_sf(
    data = sj_watershed_sf,
    aes(color = feature),
    fill = NA,
    linewidth = 1,
    linetype = "dashed") +
  
  # Roads
  geom_sf(
    data = primary_roads,
    aes(color = road_type),
    linewidth = 1) +
  
  # Optional white casing effect (no legend)
  geom_sf(
    data = primary_roads,
    color = "white",
    linewidth = 0.3,
    show.legend = FALSE) +
  
  # Combined legend for lines
  scale_color_manual(
    name = "Other features",
    values = line_cols,
    breaks = c("SJ watershed", "Main roads", "BR-101")
  ) +
  
  scale_pattern_manual(
    values = c(
      "São João River Basin APA" = "circle",
      "Poço das Antas" = "stripe",
      "Três Picos" = "crosshatch",
      "União" = "weave"
    ),
    name = "Protected areas"
  ) +
  
  scale_pattern_color_manual(
    values = cols_pa,
    name = "Protected areas"
  ) +
  
  # City labels
  ggrepel::geom_text_repel(
    data = city_labels,
    aes(x = x, y = y, label = label),
    family = "Arial Narrow",
    colour = "red3",
    fontface = "bold",
    size = 2.6,
    bg.color = "white",
    bg.r = 0.15,
    seed = 123,
    lineheight = 0.8,
    # Arguments to avoid overlap
    force = 0,
    max.iter = 0,
    box.padding = 0,
    point.padding = 0
  ) +
  
  # Water labels
  ggrepel::geom_text_repel(
    data = water_labels,
    aes(x = x, y = y, label = label),
    family = "Arial Narrow",
    colour = "dodgerblue4",
    fontface = "bold",
    size = 2.6,
    bg.color = "white",
    bg.r = 0.15, # shadow radius
    seed = 123,
    lineheight = 0.8,
    # Arguments to avoid overlap
    force = 0,
    max.iter = 0,
    box.padding = 0,
    point.padding = 0
  ) +
  
  ggspatial::annotation_scale(
    location = "br",
    style = "bar",
    bar_cols = "black",
    width_hint = 0.18,
    pad_x = unit(0.3, "cm"),
    pad_y = unit(0.3, "cm"),
    text_cex = 0.7,
    line_width = 0.7
  ) +
  ggspatial::annotation_north_arrow(
    location = "br",
    which_north = "true",
    style = ggspatial::north_arrow_nautical(),
    pad_x = unit(0.3, "cm"),
    pad_y = unit(0.8, "cm"),
    height = unit(1.8, "cm"),
    width  = unit(1.8, "cm")
  ) +
  coord_sf(expand = FALSE) +
  theme_bw(base_family = "Arial Narrow") +
  theme(
    axis.title = element_blank(),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    legend.position = "none",
  )

#### Legend --------
legend_plot = ggplot() +
  # Land use legend
  geom_raster(
    data = lulc_df,
    aes(x = x, y = y, fill = value)
  ) +
  # Protected areas legend
  geom_sf_pattern(
    data = pa_sf,
    aes(pattern = name,
        pattern_color = name),
    fill = NA,
    color = NA,
    pattern_alpha = 1,
    pattern_fill = NA,
    pattern_density = 0.2,
    pattern_spacing = 0.025,
    linewidth = 0.3) +
  
  scale_fill_manual(
    values = cols_lulc,
    name = "Land use"
  ) +
  
  scale_pattern_manual(
    values = c(
      "São João River Basin APA" = "circle",
      "Poço das Antas" = "stripe",
      "Três Picos" = "crosshatch",
      "União" = "weave"
    ),
    name = "Protected areas"
  ) +
  scale_pattern_color_manual(
    values = cols_pa,
    guide = "none"
  ) +
  theme_void() +
  theme(
    legend.position = "bottom",
    legend.box = "vertical",
    legend.title = element_text(
      face = "bold",
      size = 10
    ),
    legend.text = element_text(size = 9)
  ) +
  guides(
    fill = guide_legend(
      title.position = "top",
      nrow = 1,
      order = 1
    ),
    
    pattern = guide_legend(
      title.position = "top",
      nrow = 1,
      order = 2,
      override.aes = list(
        pattern_colour = c("black", "black", "black", "grey40"),
        fill = "white"
      )
    )
  )
legend = lemon::g_legend(legend_plot)

#### Combine ------
combo = ggdraw() +
  draw_plot(main) +
  
  # Brazil inset
  draw_plot(
    inset_brazil,
    x = 0.056,
    y = 0.779,
    width = 0.20,
    height = 0.20
  ) +
  
  # RJ inset
  draw_plot(
    inset_rj,
    x = 0.216,
    y = 0.779,
    width = 0.20,
    height = 0.20
  )

#### Export ------
png(here("outputs","plot","01p_paper1_study_area.png"), width = 1800, height = 1500, res = 300, type="cairo")

gridExtra::grid.arrange(combo,
             legend,
             nrow=2, 
             heights=c(1,0.25))

dev.off()


### Map with monitored patches -----

# Colors for line features
line_cols = c(
  "SJ watershed" = "blue4",
  "Main roads" = "#444444",
  "BR-101" = "#ff3399"
)

# City labels
city_labels = data.frame(
  x = c(787924, 767556.0, 743430, 810147, 807201),
  y = c(7510768, 7493169.8, 7486271, 7506581, 7492918),
  label = c(
    "Casimiro de Abreu",
    "Silva Jardim",
    "Rio Bonito",
    "Rio das Ostras",
    "Cabo Frio"
  )
)

# Water labels
water_labels = data.frame(
  x = c(777438, 812467),
  y = c(7495191, 7495655),
  label = c(
    "LAKE\nJUTURNAIBA",
    "ATLANTIC\nOCEAN"
  )
)

### Land use colors
# Fixed land-use categories
lulc_df = as.data.frame(raster_lulc_2024, xy = TRUE, na.rm = TRUE)
names(lulc_df)[3] = "value"

lulc_df$value = factor(lulc_df$value,
                       levels = 1:6,
                       labels = c("Forest",
                                  "Non-forest formation",
                                  "Wetland",
                                  "Agriculture",
                                  "Water",
                                  "Built-up"))

lulc_levels = levels(lulc_df$value)

# Ensure the colour vector is named using the land-use labels
cols_lulc = c(
  "Forest" = "#32a65e", 
  "Non-forest formation" = "#ad975a", 
  "Wetland" = "#519799",
  "Agriculture" = "#D1D100", 
  "Water" = "#0000FF", 
  "Built-up" = "#d4271e"
)

# Common scale for all maps
lulc_scale = scale_fill_manual(
  values = cols_lulc,
  limits = lulc_levels,
  breaks = lulc_levels,
  drop = FALSE,
  na.translate = FALSE,
  name = "Land use"
)

#### Hillshade ----
topo_p = terra::project(topo_r, raster_lulc_2024, method = "bilinear")
slope_rad = terra::terrain(topo_p, "slope", unit = "radians")
aspect_rad = terra::terrain(topo_p, "aspect", unit = "radians")
hs_full = terra::shade(slope_rad, aspect_rad, angle = 40, direction = 315) # sun from the NW
plot(hs_full)

# Main map: coarser version (lighter to draw). Insets use the full resolution
hs_df = as.data.frame(terra::aggregate(hs_full, fact = 2), xy = TRUE, na.rm = TRUE)
names(hs_df)[3] = "hs"
# A black layer, transparent where the terrain is lit and darker in the shade
hs_df$a = scales::rescale(-hs_df$hs, to = c(0, 0.55))

#### Zoom windows (square, padded) ----
inset_defs = list(
  A = list(title = "Boa Esperança", ids = "Boa_Esperanca"),
  B = list(title = "Imbaú I",  ids = c("Imbau.I")),
  C = list(title = "Afetiva",  ids = c("Imbau.II")),
  D = list(title = "Rio Vermelho",  ids = "Rio.Vermelho"))

# PAD = size of the padding (i.e., buffer)
square_bb = function(ids, pad = 200) {
  bb = sf::st_bbox(sf::st_union(dplyr::filter(patches_sf, patch_id %in% ids)))
  cx = unname(bb["xmin"] + bb["xmax"]) / 2
  cy = unname(bb["ymin"] + bb["ymax"]) / 2
  h  = max(unname(bb["xmax"] - bb["xmin"]), unname(bb["ymax"] - bb["ymin"])) / 2 + pad
  c(xmin = cx - h, xmax = cx + h, ymin = cy - h, ymax = cy + h)
}

# Rectangles drawn on the main map (same extent as each inset)
zoom_boxes = dplyr::bind_rows(lapply(names(inset_defs), function(id) {
  b = square_bb(inset_defs[[id]]$ids)
  data.frame(id = id, xmin = b["xmin"], xmax = b["xmax"], ymin = b["ymin"], ymax = b["ymax"])
}))

#### Hatch style (spacing is relative to the panel size: tune it) ----
hatch = list(
  pattern = "stripe",
  pattern_angle = 45,
  pattern_colour = "black",
  pattern_fill = NA,
  # pattern_density: smaller values mean thinner stripes
  pattern_density = 0.15,
  # pattern_alpha: controls the transparency of the stripes
  pattern_alpha = 0.7
)

#### Main map ----
lab_layer = function(df, col) {
  ggrepel::geom_text_repel(data = df, aes(x = x, y = y, label = label), family = "Arial Narrow",
                           colour = col, fontface = "bold", size = 2.6, bg.color = "white", bg.r = 0.15,
                           seed = 123, lineheight = 0.8, force = 0, max.iter = 0,
                           box.padding = 0, point.padding = 0)
}

main2 = ggplot() +
  geom_raster(data = lulc_df, aes(x, y, fill = value)) +
  scale_fill_manual(values = cols_lulc, name = "Land use") +
  geom_raster(data = hs_df, aes(x, y, alpha = a), fill = "black") +   # shaded relief
  scale_alpha_identity() +
  do.call(geom_sf_pattern, c(list(data = patches_sf, fill = NA, colour = "black", linewidth = 0.25,
                                  pattern_spacing = 0.025), hatch)) +
  geom_sf(data = primary_roads, aes(color = road_type), linewidth = 1) +
  geom_sf(data = primary_roads, color = "white", linewidth = 0.3, show.legend = FALSE) +
  scale_color_manual(values = line_cols, guide = "none") +
  geom_rect(data = zoom_boxes, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
            inherit.aes = FALSE, fill = NA, colour = "red3", linewidth = 0.7) +
  # geom_text(
  #   data = zoom_boxes,
  #   aes(x = xmin, y = ymax, label = id),
  #   inherit.aes = FALSE,
  #   colour = "red3",
  #   fontface = "bold",
  #   size = 4,
  #   hjust = 0,
  #   vjust = -0.1
  # ) +
  lab_layer(city_labels, "red3") + lab_layer(water_labels, "dodgerblue4") +
  ggspatial::annotation_scale(location = "br", style = "ticks", bar_cols = "black", width_hint = 0.18,
                              pad_x = unit(0.3, "cm"), pad_y = unit(0.3, "cm"), text_cex = 0.7, line_width = 0.7) +
  ggspatial::annotation_north_arrow(location = "br", which_north = "true",
                                    style = ggspatial::north_arrow_nautical(),
                                    pad_x = unit(0.3, "cm"), pad_y = unit(0.8, "cm"),
                                    height = unit(1.8, "cm"), width = unit(1.8, "cm")) +
  coord_sf(expand = FALSE) +
  theme_bw(base_family = "Arial Narrow") +
  theme(axis.title = element_blank(), panel.grid = element_blank(), legend.position = "none")

#### Insets ----
make_inset = function(id) {
  def = inset_defs[[id]]; bb = square_bb(def$ids)
  ext_i = terra::ext(bb["xmin"], bb["xmax"], bb["ymin"], bb["ymax"])
  
  lulc_i = as.data.frame(terra::crop(raster_lulc_2024, ext_i), xy = TRUE, na.rm = TRUE)
  names(lulc_i)[3] = "value"
  lulc_i$value <- factor(
    lulc_i$value,
    levels = 1:6,
    labels = lulc_levels
  )
  hs_i = as.data.frame(terra::crop(hs_full, ext_i), xy = TRUE, na.rm = TRUE)
  names(hs_i)[3] = "hs"
  hs_i$a = scales::rescale(-hs_i$hs, to = c(0, 0.55), from = range(-hs_df$hs))   # same shading scale as the main map
  
  ggplot() +
    geom_raster(data = lulc_i, aes(x, y, fill = value)) +
    lulc_scale + guides(fill = "none") +
    geom_raster(data = hs_i, aes(x, y, alpha = a), fill = "black") +
    scale_alpha_identity() +
    do.call(geom_sf_pattern, c(list(data = dplyr::filter(patches_sf, patch_id %in% def$ids),
                                    fill = NA, colour = "black", linewidth = 0.1,
                                    pattern_spacing = 0.045), hatch)) +
    coord_sf(xlim = bb[c("xmin", "xmax")], ylim = bb[c("ymin", "ymax")], expand = FALSE) +
    ggspatial::annotation_scale(location = "br", style = "ticks", width_hint = 0.1, text_cex = 0.6) +
    # Names of the insets
    # labs(title = paste0(id, ". ", def$title)) +
    theme_bw(base_family = "Arial Narrow") +
    theme(axis.title = element_blank(), axis.text = element_blank(), axis.ticks = element_blank(),
          panel.grid = element_blank(), plot.title = element_text(face = "bold", size = 10),
          panel.border = element_rect(colour = "red3", linewidth = 0.5))
}
inset_plots = lapply(names(inset_defs), make_inset)

#### Legend ----
legend_plot2 = ggplot() +
  geom_tile(data = data.frame(x = 0, y = 0, value = factor(levels(lulc_df$value), levels = levels(lulc_df$value))),
            aes(x, y, fill = value)) +
  do.call(geom_sf_pattern, c(list(data = dplyr::mutate(patches_sf, name = "Patches with GLTs"),
                                  mapping = aes(pattern = name), fill = NA, colour = NA,
                                  pattern_spacing = 0.025), hatch)) +
  scale_fill_manual(values = cols_lulc, name = "Land use") +
  scale_pattern_manual(values = c("Patches with GLTs" = "stripe"), name = "Patches") +
  guides(fill = guide_legend(title.position = "top", nrow = 1, order = 1),
         pattern = guide_legend(title.position = "top", order = 2, override.aes = list(fill = "white"))) +
  theme_void() +
  theme(legend.position = "bottom", legend.box = "horizontal",
        legend.title = element_text(face = "bold", size = 10), legend.text = element_text(size = 9))
legend2 = lemon::g_legend(legend_plot2)

#### Combine ----
# Combine: main map (+ Brazil / RJ insets) | 3 zoomed insets on the right
# combo2 = ggdraw() + draw_plot(main2) +
#   draw_plot(inset_brazil, x = 0.056, y = 0.779, width = 0.20, height = 0.20) +
#   draw_plot(inset_rj,     x = 0.216, y = 0.779, width = 0.20, height = 0.20)

# Insets stacked vertically
insets_col = wrap_plots(
  inset_plots,
  ncol = 1,
  heights = c(1, 1, 1, 1)
)

# Main map on the left + three insets on the right
# TO PUT THE MAP OF BRAZIL: REPLACE main2 WITH combo2
top = main2 + insets_col +
  
  plot_layout(
    ncol = 2,
    widths = c(3.2, 1)
  )

# Add the legend underneath, spanning the full figure
final_map = top / legend2 +
  
  plot_layout(
    heights = c(1, 0.12)
  )

# Display
final_map

#### Export -----
png(here("outputs","plot","Axis2","Study_area_SEM.png"), 
    width = 2800, 
    height = 1700, 
    res = 300, type="cairo")
top
dev.off()
