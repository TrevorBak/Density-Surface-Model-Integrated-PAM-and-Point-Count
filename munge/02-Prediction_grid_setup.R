
#need to setup the clipping to within XX meters

# Generate a grid
# HALEbnd.rev from below in code used to define the study/inference area and plotting for maps
#Renaming for consistency with rest of code
HALEbnd.rev = HALEbnd_rev
HALEbnd <- HALEbnd.rev %>%
  select(OBJECTID, x = utmx, y = utmy)
# determine the extent of the study area
min(HALEbnd$x)
min(HALEbnd$y)
round(min(HALEbnd$x),-1)
round(max(HALEbnd$y),-1)
diff.x <- round(max(HALEbnd$x) - min(HALEbnd$x),-2)
diff.y <- round(max(HALEbnd$y) - min(HALEbnd$y),-2)
# define extent of the study area grid
my_seq_x <- seq(0, 7300, by = 100)
my_seq_x <- my_seq_x + 796900
my_seq_y <- seq(0, 7300, by = 100)
my_seq_y <- my_seq_y + 2289500
res_r <- 100
# create study area grid
pred.grid <- as.data.frame(expand.grid(x=my_seq_x,
                                       y=my_seq_y,
                                       nu=1.0))
str(pred.grid)
ggplot() +
  geom_point(data=pred.grid, aes(x=x, y=y)) +
  geom_polygon(data=HALEbnd, aes(x=x, y=y), 
               fill=I("olivedrab3"), alpha=I(0.7)) +
  coord_fixed()
# produces a plot of the grid and overlays the study area polygon; all looks good

# convert boundary data.frame to sf
bnd.sf <- st_as_sf(HALEbnd, coords = c("x", "y"), crs = "+proj=utm +zone=4")
# combine points into a MultiPoint object
bnd.sf.poly <- bnd.sf %>%
  # group_by(OBJECTID) %>%
  summarise(geometry = st_combine(geometry))
# convert MultiPoint to Polygon feature
bnd <- bnd.sf.poly %>%
  st_cast("POLYGON")
# create polygon of a regular spaced grid
poly.sa <- st_make_grid(bnd, square = T, cellsize = c(res_r, res_r)) %>%
  st_sf()

# intersect grid with boundary
pred.grid <- poly.sa[bnd, col = 'black', add = T]

# convert subset grid from sf to data.frame
pred.sa <- as.data.frame(pred.grid, xy = T) %>%
  dplyr::mutate(nu = 1)
pred.sa <- sf_to_df(pred.sa, fill = T) 
pred.sa <- pred.sa %>%
  select(X = x, Y = y, nu)


All_points_ARU = All_points_ARU |> rename(
  Easting = X, Northing = Y
)

pred.grid = pred.grid |> st_as_sf(coords = c("Easting","Northing"), remove = FALSE, crs = "+proj=utm +zone=4") 

All_Points_ARU_2022 = All_points_ARU |> filter(Year == 2022)

All_Points_ARU_2022 = All_Points_ARU_2022 |> st_as_sf(coords = c("Easting","Northing"), remove = FALSE, crs = "+proj=utm +zone=4") 

# plot(pred.compare)
# 
# ggplot(data = pred.compare,
#                       aes(Easting, Northing))+
#   theme(fill = "blue") + 
#   coord_equal() +
#   geom_polygon(data = sa_boundary,  fill = NA, color ="black")
#st_write(pred.compare, "data/Processed_Data/HAAM_Prediction_Grid.shp")

#Graphical Elements----
#For plotting 
# Spatial data frames for boundary and DS surveys
sa_boundary <- HALEbnd.rev %>%
  sf::st_as_sf(coords = c("utmx","utmy"),remove = FALSE, crs = "+proj=utm +zone=4") %>%
  mutate(Easting = utmx, 
         Northing = utmy)


sa_Points_2022 <- All_Points_DS_2022 %>%
  sf::st_as_sf(coords = c("utmX","utmY"),remove = FALSE, crs = "+proj=utm +zone=4") %>%
  mutate(Easting = utmX, 
         Northing = utmY) %>%
  st_filter(st_cast(summarize(sa_boundary),"POLYGON"))

#plot(st_cast(summarize(sa_boundary),"POLYGON"))



