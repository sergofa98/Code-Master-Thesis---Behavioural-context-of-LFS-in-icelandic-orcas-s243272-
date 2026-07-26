## CUSTOM MAP FOR METHODS
# plot supported by IA

library(ggplot2)
library(sf)
library(rnaturalearth)
library(rnaturalearthdata)
library(marmap)
library(metR)
library(cowplot)
library(ggspatial)
library(dplyr)
library(scales)
library(ggrepel)
library(units)
library(giscoR)
library(R.matlab)
library(ggnewscale)


study_N <- 63.4957
study_S <- 63.2784
study_W <- -20.6349
study_E <- -20.1349

margin <- 0.15
main_N <- study_N + margin
main_S <- study_S - margin
main_W <- study_W - margin
main_E <- study_E + margin



bathy_data <- getNOAA.bathy(
  lon1 = main_W - 0.5,
  lon2 = main_E + 0.5,
  lat1 = main_S - 0.5,
  lat2 = main_N + 0.5,
  resolution = 0,
  keep = TRUE
)

bathy_df <- fortify.bathy(bathy_data)
names(bathy_df) <- c("lon", "lat", "depth")
sea_df <- bathy_df %>% filter(depth <= 0)

iceland_coast <- gisco_get_coastallines(resolution = "01", epsg = "4326")

bbox_area <- st_bbox(c(
  xmin = main_W - 0.1,
  xmax = main_E + 0.1,
  ymin = main_S - 0.1,
  ymax = main_N + 0.1
), crs = 4326) %>% st_as_sfc()

iceland_crop <- st_intersection(iceland_coast, bbox_area) %>%
  st_make_valid()

world_sf <- ne_countries(scale = "large", returnclass = "sf")


ruta_datos <- "C:/MSc Ocenography/Master Thesis - Orca Project/Data Analysis/Dive Profiles"

files <- list.files(
  ruta_datos,
  pattern = "\\.(mat|ma1)$",
  full.names = TRUE
)

dtags_all <- lapply(files, function(f) {
  
  d <- readMat(f)
  
  if(!is.null(d$pos.tagon)) {
    
    df <- as.data.frame(d$pos.tagon)
    names(df) <- c("lat", "lon")
    
    df$tag <- tools::file_path_sans_ext(basename(f))
    
    return(df)
  } else {
    return(NULL)
  }
})

dtags_all <- do.call(rbind, dtags_all)

dtags_all <- dtags_all %>%
  filter(!is.na(lat), !is.na(lon))


my_blues <- c("oo22_166a" = "#41ae76","oo22_170a" = "#238b45", "oo22_171a" = "#006d2c","oo22_228a" = "#00441b",
              "oo23_181a" = "#9ebcda", "oo23_188a" = "#8c96c6","oo23_188b" ="#8c6bb1", "oo23_191a" = "#88419d",
              "oo23_191b" = "#810f7c", "oo23_196a" = "#4d004b",
              "oo24_184a" = "#0570b0", "oo24_184b" = "#045a8d", "oo24_197a" = "#023858")




contour_breaks_deep <- seq(-2000, -500, by = 100)
contour_breaks_mid  <- seq(-500, -100, by = 50)
contour_breaks_fine <- seq(-100, 0, by = 25)

label_breaks <- c(-2000, -1500, -1000, -750, -500,
                  -400, -300, -200, -150, -100,
                  -75, -50, -25)



locations <- data.frame(
  name = "Vestmannaeyjar",
  lon  = -20.2744,
  lat  =  63.4353
)


main_map <- ggplot() +
  
  # Contornos
  geom_contour(
    data = sea_df,
    aes(x = lon, y = lat, z = depth),
    breaks = contour_breaks_deep,
    color = "#636363",
    linewidth = 0.15,
    alpha = 0.5
  ) +
  
  geom_contour(
    data = sea_df,
    aes(x = lon, y = lat, z = depth),
    breaks = contour_breaks_mid,
    color = "#636363",
    linewidth = 0.25,
    alpha = 0.7
  ) +
  
  geom_contour(
    data = sea_df,
    aes(x = lon, y = lat, z = depth),
    breaks = contour_breaks_fine,
    color = "#636363",
    linewidth = 0.35,
    alpha = 0.9
  ) +
  
  metR::geom_text_contour(
    data = sea_df,
    aes(
      x = lon,
      y = lat,
      z = depth,
      label = paste0(abs(after_stat(level)), " m")
    ),
    breaks = label_breaks,
    label.placer = label_placer_flattest(),
    size = 2,
    color = "black",
    stroke = 0.15,
    family = "serif"
  ) +
  
  # Tierra
  geom_sf(
    data = iceland_crop,
    fill = "#D8D0C8",
    color = "black",
    linewidth = 0.4
  ) +
  
  # DTAGS
  geom_point(
    data = dtags_all,
    aes(x = lon, y = lat, color = tag),
    size = 1,
    alpha = 0.7
  ) +
  
  scale_color_manual(values = my_blues, name = "DTag") +
  
  # Localización
  geom_point(
    data = locations,
    aes(x = lon, y = lat),
    size = 2,
    shape = 21,
    fill = "black",
    color = "white"
  ) +
  
  geom_text_repel(
    data = locations,
    aes(x = lon, y = lat, label = name),
    size = 3.5,
    fontface = "bold",
    bg.color = "white",
    bg.r = 0.15,
    family = "serif"
  ) +
  
  # Escala
  annotation_scale(location = "bl", width_hint = 0.3) +
  
  coord_sf(
    xlim = c(main_W, main_E),
    ylim = c(main_S, main_N),
    expand = FALSE
  ) +
  
  scale_x_continuous(
    breaks = seq(-21, -19.5, by = 0.5),
    labels = function(x) paste0(abs(x), "°W")
  ) +
  
  scale_y_continuous(
    breaks = seq(63.1, 63.7, by = 0.2),
    labels = function(x) paste0(x, "°N")
  ) +
  
  labs(x = NULL, y = NULL) +
  
  theme_bw() +
  theme(
    text = element_text(family = "serif"),
    panel.background = element_rect(fill = "white"),
    panel.grid.major = element_line(color = "grey85", linetype = "dotted"),
    panel.border = element_rect(color = "#636363"),
    legend.position = "right",
    axis.text = element_text(size = 8, family = "serif")
  )


print(main_map)