# install_github("richardli/surveyPrev",force = T)
# install_github("richardli/SUMMER")
library(surveyPrev)
library(SUMMER)
library(terra)
library(sf)
library(tidyverse)

library(here)
# file.create(".here") 
# here::dr_here()   
source_path <- here::here()




pop.abbrev <- "zmb"
year <- 2022
pop.dir <- here("Zambia_data","worldpop")
#------first sum up 100m*100m rasters female 15-49------


f_15_name <- paste0(pop.dir, "/", pop.abbrev, '_f_15_','2022_CN_100m_R2025A_v1.tif')
f_20_name <- paste0(pop.dir, "/", pop.abbrev, '_f_20_','2022_CN_100m_R2025A_v1.tif')
f_25_name <- paste0(pop.dir, "/", pop.abbrev, '_f_25_','2022_CN_100m_R2025A_v1.tif')
f_30_name <- paste0(pop.dir, "/", pop.abbrev, '_f_30_','2022_CN_100m_R2025A_v1.tif')
f_35_name <- paste0(pop.dir, "/", pop.abbrev, '_f_35_','2022_CN_100m_R2025A_v1.tif')
f_40_name <- paste0(pop.dir, "/", pop.abbrev, '_f_40_','2022_CN_100m_R2025A_v1.tif')
f_45_name <- paste0(pop.dir, "/", pop.abbrev, '_f_45_','2022_CN_100m_R2025A_v1.tif')
r <- rast(f_45_name) + rast(f_40_name) + rast(f_35_name) + rast(f_30_name) +
  rast(f_25_name) + rast(f_20_name) + rast(f_15_name)

plot(log1p(r), main = "log(1 + Female pop 15–49)")


#------agg with fact=3 get 12337 nonempty cell------

 fact=3
 r10k <- aggregate(r, fact = fact, fun = sum, na.rm = TRUE)
df10k <- as.data.frame(r10k, xy = TRUE, na.rm = TRUE)
names(df10k)[1:2] <- c("LONGNUM", "LATNUM")
names(df10k)[3]   <- "pop"
df10k$DHSCLUST    <- seq_len(nrow(df10k))
dim(df10k)
hist(df10k$pop)
# should be around 10k-ish
plot(log1p(r10k), main = "log(1 + Female pop 15–49)")


#------agg with fact=3 get 12337 nonempty cell------

poly.adm1 <- geodata::gadm(country="ZMB", level=1, path=tempdir())
poly.adm1 <- sf::st_as_sf(poly.adm1, crs = 4326)

poly.adm2 <- geodata::gadm(country="ZMB", level=2, path=tempdir())
poly.adm2 <- sf::st_as_sf(poly.adm2, crs = 4326)
poly.adm2$admin2.name.full=paste0(poly.adm2$NAME_1,"_",poly.adm2$NAME_2)




adm1_lab <- st_point_on_surface(poly.adm1)

ggplot() +
  geom_sf(data = poly.adm2, fill = NA, linewidth = 0.15) +
  geom_sf(data = poly.adm1, fill = NA, linewidth = 0.6) +
  geom_sf_text(data = adm1_lab, aes(label = NAME_1), size = 3) +
  theme_minimal()


geo_sf <- sf::st_as_sf(df10k, coords = c("LONGNUM", "LATNUM"), crs = 4326, remove = FALSE)
geo_sf$ADM1NAME="c"
pop_cluster<-clusterInfo(  geo=geo_sf,
                           poly.adm1=poly.adm1,
                           poly.adm2 = poly.adm2,
                           by.adm1 = "NAME_1",
                           by.adm2 = "NAME_2",
                           map = T)


pop_cluster_set <- pop_cluster$data
bad_ids <- unique(c(pop_cluster$wrong.points, pop_cluster$fixed.points))
pop_cluster_set <- pop_cluster_set[!(pop_cluster_set$cluster %in% bad_ids), ]
pop_cluster_set <- pop_cluster_set %>%
  left_join(
    sf::st_drop_geometry(geo_sf) %>% dplyr::select(DHSCLUST, pop),
    by = c("cluster" = "DHSCLUST")
  )

pop_cluster_set <- pop_cluster_set %>%
  rename(
    NAME_1 = admin1.name,
    NAME_2 = admin2.name,
    population = pop
  )





dim(pop_cluster_set)

table(pop_cluster_set$NAME_1)

sim_pop <- pop_cluster_set %>%
  group_by(admin1.name = NAME_1) %>%
  summarise(
    EA_wpop  = dplyr::n(),
    pop_wpop  = sum(population, na.rm = TRUE),
    pop_min  = min(population, na.rm = TRUE),
    
    .groups = "drop"
  )


saveRDS(pop_cluster_set, here("Zambia_data", "pop_cluster_set.rds"))
save(poly.adm1, poly.adm2, file = here("Zambia_data", "poly.adm.RData"))


