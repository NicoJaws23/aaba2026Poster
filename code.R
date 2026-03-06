library(sf)
library(sp)
library(adehabitatHR)
library(terra)
library(tidyverse)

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

