library(adehabitatHR)
library(leaflet)
library(mapview)
library(tidyverse)
library(sf)
library(lubridate)
library(terra)
#####Geospatial####
x <- read_csv(file.choose())
head(x)
names(x)

# Install the package if you haven't already
# install.packages("tidyr")
x_cleaned <- x |>
  drop_na("utm_x") |>
  drop_na("utm_y")


# convert dataframe to sf object
gps_sf <- st_as_sf(
  x_cleaned,
  coords = c("Final_x", "Final_y"),
  crs = 32718   # WGS84 / UTM zone 18S
)

# transform to lat/lon
gps_latlon <- st_transform(gps_sf, crs = 4326)

# extract coordinates back into columns
x_cleaned$lon <- st_coordinates(gps_latlon)[,1]
x_cleaned$lat <- st_coordinates(gps_latlon)[,2]

c <- x_cleaned |>
  filter(GroupID == "Lagothrix C")
names(c)
pts <- st_as_sf(c, coords = c("utm_x", "utm_y"), crs = 32718)
plot(c$utm_x, c$utm_y)
pts_sp <- as(pts, "Spatial")
plot(pts_sp)
kud <- kernelUD(pts_sp, h = "LSCV", grid = 500, extent = 0.5)
plot(kud)
hr95 <- getverticeshr(kud, percent = 95)
plot(hr95)
hr95_sf <- st_as_sf(hr95)
hr95_sf <- st_transform(hr95_sf, 4326)
st_write(hr95_sf, "C:\\Users\\Jawor\\Desktop\\Anthropology\\AABA\\AABA_2026\\hr95_LagothrixC.geojson", driver = "GeoJSON")
#############################################################
d <- x_cleaned |>
  filter(GroupID == "Lagothrix D")
pts <- st_as_sf(d, coords = c("utm_x", "utm_y"), crs = 32718)

pts_sp <- as(pts, "Spatial")
kud <- kernelUD(pts_sp, h = "href", grid = 500)
plot(kud)
hr95 <- getverticeshr(kud, percent = 95)
plot(hr95)
hr95_sf <- st_as_sf(hr95)
hr95_sf <- st_transform(hr95_sf, 4326)
st_write(hr95_sf, "C:\\Users\\Jawor\\Desktop\\Anthropology\\AABA\\AABA_2026\\hr95_LagothrixD.geojson", driver = "GeoJSON")
###########################################################
g <- x_cleaned |>
  filter(GroupID == "Lagothrix G")
pts <- st_as_sf(g, coords = c("utm_x", "utm_y"), crs = 32718)

pts_sp <- as(pts, "Spatial")
kud <- kernelUD(pts_sp, h = "href", grid = 500)
plot(kud)
hr95 <- getverticeshr(kud, percent = 95)
plot(hr95)
hr95_sf <- st_as_sf(hr95)
hr95_sf <- st_transform(hr95_sf, 4326)
st_write(hr95_sf, "C:\\Users\\Jawor\\Desktop\\Anthropology\\AABA\\AABA_2026\\hr95_LagothrixG.geojson", driver = "GeoJSON")
###########################################################
p <- x_cleaned |>
  filter(GroupID == "Lagothrix P")
pts <- st_as_sf(p, coords = c("utm_x", "utm_y"), crs = 32718)
plot(p$utm_x, p$utm_y)
pts_sp <- as(pts, "Spatial")
plot(pts_sp)
kud <- kernelUD(pts_sp, h = "href", grid = 500)
plot(kud)
hr95 <- getverticeshr(kud, percent = 95)
plot(hr95)
hr95_sf <- st_as_sf(hr95)
hr95_sf <- st_transform(hr95_sf, 4326)
st_write(hr95_sf, "C:\\Users\\Jawor\\Desktop\\Anthropology\\AABA\\AABA_2026\\hr95_LagothrixP.geojson", driver = "GeoJSON")

################################Ignore everything above this##########################
trails <- st_read("https://raw.githubusercontent.com/NicoJaws23/creative-data-visualization/refs/heads/main/TBS_Trails.geojson") |>
  st_transform(32718)
river <- st_read("https://raw.githubusercontent.com/NicoJaws23/creative-data-visualization/refs/heads/main/rio_tiputini.geojson") |>
  st_transform(32718)

viewHR <- function(df, trailsDF, riverDF, groupID, HRcolor, elevation = c("Y", "N")){
  pts <- st_as_sf(df, coords = c("utm_x", "utm_y"), crs = 32718)
  pts_sp <- as(pts, "Spatial")
  proj4string(pts_sp) <- CRS("+proj=utm +zone=18 +south +datum=WGS84 +units=m +no_defs")
  pts_simple <- SpatialPoints(pts_sp@coords, proj4string = CRS("+proj=utm +zone=18 +south +datum=WGS84"))
  khr <- kernelUD(pts_simple, h = "href")
  hr <- getverticeshr(khr, percent = 95)
  hr_sf <- st_as_sf(hr)
  hr_layer <- mapview(hr_sf, col.regions = HRcolor, color = HRcolor, alpha.regions = 0.4, layer.name = paste(groupID, "Home Range"))
  trail_layer <- mapview(trailsDF, color = "orange", layer.name = "Trails", lwd = 2)
  river_layer <- mapview(riverDF, color = "blue", layer.name = "River", lwd = 2)
  map <- hr_layer + trail_layer + river_layer
  return(list(map = map, homerange = hr_sf))
}

c <- read_csv(file.choose())
plot(c$utm_x, c$utm_y)
cHR <- viewHR(c, trails, river, "C", "tan4")
cHR$map
st_write(cHR$homerange, "C:\\Users\\Jawor\\Desktop\\Anthropology\\AABA\\AABA_2026\\hr95_LagothrixC.geojson", driver = "GeoJSON")

d <- read_csv(file.choose())
plot(d$utm_x, d$utm_y)
dHR <- viewHR(d, trails, river, "D", "tan4")
dHR$map
st_write(dHR$homerange, "C:\\Users\\Jawor\\Desktop\\Anthropology\\AABA\\AABA_2026\\hr95_LagothrixD.geojson", driver = "GeoJSON")

g <- read_csv(file.choose())
plot(g$utm_x, g$utm_y)
gHR <- viewHR(g, trails, river, "G", "tan4")
gHR$map
st_write(gHR$homerange, "C:\\Users\\Jawor\\Desktop\\Anthropology\\AABA\\AABA_2026\\hr95_LagothrixG.geojson", driver = "GeoJSON")

p <- read_csv(file.choose())
plot(p$utm_x, p$utm_y)
pHR <- viewHR(p, trails, river, "P", "tan4")
pHR$map
st_write(pHR$homerange, "C:\\Users\\Jawor\\Desktop\\Anthropology\\AABA\\AABA_2026\\hr95_LagothrixP.geojson", driver = "GeoJSON")
####################################################
###Figure Time######
library(ggplot2)

df <- read_csv(file.choose())

movement_data <- df %>%
  filter(Control == FALSE) |>
  mutate(
    AwayTowardsNone = str_remove(AwayTowardsNone, "/"),
    UpDownNone = str_remove(UpDownNone, "/"),
    AwayTowardsNone = na_if(AwayTowardsNone, "NA"),
    UpDownNone = na_if(UpDownNone, "NA")
  ) %>%
  filter(Playback_Species %in% c("Jaguar", "Harpy Eagle")) %>%
  pivot_longer(
    cols = c(AwayTowardsNone, UpDownNone),
    names_to = "Movement_Type",
    values_to = "Direction"
  ) %>%
  filter(!is.na(Direction))

movement_counts <- movement_data %>%
  count(Playback_Species, Direction)

movement_counts$Direction <- factor(
  movement_counts$Direction,
  levels = c("Away", "Towards", "Up", "Down", "None")
)

ggplot(movement_counts,
       aes(x = Direction, y = n, fill = Playback_Species)) +
  geom_bar(stat = "identity", position = "dodge") +
  labs(
    x = "Movement Direction",
    y = "Count of Responses",
    fill = "Predator",
    title = "Movement Responses to Predator Playbacks"
  ) +
  theme_classic()
