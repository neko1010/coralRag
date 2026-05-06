library(raster)
#library(tidyverse)
library(dplyr)
library(ggspatial)
library(sf)
library(magrittr)
library(rmapshaper)
library(rnaturalearth)
library(rnaturalearthdata)
library(ggspatial)
library(grid)
library(ggplot2)

#Inset map with roads and shehia
#gadm3_3 <- readRDS("~/Pemba_Project/MapData/gadm36_TZA_3_sf.rds")
Pemba <- read_sf("../data/pemmy.shp")
Unguja <- read_sf("../data/UngujaShapefile.shp")

africamap <- ne_countries(scale = 'medium', type = 'map_units',
                          returnclass = 'sf',continent="africa")

Tz <- filter(africamap,admin=="United Republic of Tanzania")
TzBbox<-st_bbox(Tz)
sf_use_s2(FALSE)
Tanzania<-st_crop(africamap, TzBbox)

maptheme<-theme(axis.title = element_text(color="black",size=16),
                axis.text = element_text(color="black",size=8),
                axis.ticks  = element_line(color="black"))


bigMap<-ggplot(Pemba)+
  geom_sf(fill="lightgrey",color=NA,size=0.3)+
  geom_sf(data = Unguja,fill="lightgrey",color=NA,size=0.3)+
  geom_sf(data = Tz,fill="lightgrey",color=NA,size=0.3)+
  annotate(geom = "text", x = 39.77, y = -5.2, label = "Pemba", fontface = "italic", color = "black", size = 3.5)+
  annotate(geom = "text", x = 39.35, y = -6.2, label = "Unguja", fontface = "italic", color = "black", size = 3.5)+
  xlim(39.1,39.88)+
  ylim(-6.5, -4.9) +
  scale_size(range = c(5,15)) +
  annotation_scale(location = "br", width_hint = 0.5) +ylab("")+xlab("")+
  theme_bw()+maptheme+xlab("Longitude")+ylab("Latitude")

bigMap



smallMap<-ggplot() + geom_sf(data = Tz, fill="#bdbdbd")+
  coord_sf(expand = FALSE)+ theme_bw()+
  geom_rect(aes(xmin=39.1, xmax=40.1, ymin=-6.5, ymax=-4.5),fill="#e7298a", color="black", alpha=0.3)+
  annotate(geom = "text", x = 35, y = -6, label = "Tanzania", fontface = "italic", color = "black", size = 3.5)+
  theme(plot.margin=unit(c(0.5,-4,0.5,0),"cm"))+
  theme(panel.border = element_rect()) +
  theme(axis.text.x = element_text(angle = 75, vjust = 0.5, hjust=1))



cowplot::ggdraw() +
  cowplot::draw_plot(bigMap) +
  cowplot::draw_plot(smallMap, x = 0.20, y = 0.68, width = 0.3, height = 0.3)

