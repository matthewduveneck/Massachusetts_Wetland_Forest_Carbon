#litter and other destructive biomass samples
#Matthew Duveneck 1/28/2026
#quadrat=.5mX.5m
#library(tidyr) #needed for "complete" function below.
data_FULL<-read.csv("Y:/duveneck/MA_wetlands_carbon/litter/HSAP_Vegetation_Weights_compiled.csv")

data<-subset(data_FULL, !(data_FULL$SITE=="Lyman"&data_FULL$QUADRAT_DIST_FT==24)) #remove extra quadrats to be consistant.
data[is.na(data)]<-0#turn NA's into zeros.
head(data)
data$data_tot<-(data$BAG1_DRY_G+data$bag.2.wet.mass..g.)-data$EMPTY_BAG_G #add multiple bags per quadrant and subtract empty bag.
data$data_tot[data$data_tot<0]<-0#make data zero if less than zero (empty bag only) from no collection sites.


site_agg<-as.data.frame(aggregate(data$data_tot, by=list(data$SITE, data$MACROPLOT, data$TYPE), FUN="sum"))
names(site_agg)<-c("site", "plot_type", "TYPE", "biomass_g_2quadrats")  
site_agg$tree_car_gm2<-site_agg$biomass_g_2quadrats*2*.5#grams of biomass per two quadrats to grams of CARBON  per m2.
#write.csv(site_agg, file= "Y:/duveneck/MA_wetlands_carbon/litter/herb_shrub_litter_output_by_plot.csv")

herb<-subset(site_agg, site_agg$TYPE=="herb")
write.csv(herb, file= "Y:/duveneck/MA_wetlands_carbon/data/herb_output_by_plot.csv")
herb_agg_mean<-aggregate(herb$tree_car_gm2, by=list(herb$site), FUN="mean")
herb_agg_sd<-aggregate(herb$tree_car_gm2, by=list(herb$site), FUN="sd")
shrub<-subset(site_agg, site_agg$TYPE=="shrub")
write.csv(shrub, file= "Y:/duveneck/MA_wetlands_carbon/data/shrub_output_by_plot.csv")

shrub_agg_mean<-aggregate(shrub$tree_car_gm2, by=list(shrub$site), FUN="mean")
shrub_agg_sd<-aggregate(shrub$tree_car_gm2, by=list(shrub$site), FUN="sd")
litter<-subset(site_agg, site_agg$TYPE=="litter")
write.csv(litter, file= "Y:/duveneck/MA_wetlands_carbon/data/litter_output_by_plot.csv")

litter_agg_mean<-aggregate(litter$tree_car_gm2, by=list(litter$site), FUN="mean")
litter_agg_sd<-aggregate(litter$tree_car_gm2, by=list(litter$site), FUN="sd")
herb_shrub_litter<-cbind(herb_agg_mean$x, herb_agg_sd$x,shrub_agg_mean$x, shrub_agg_sd$x,litter_agg_mean$x, litter_agg_sd$x)
colnames(herb_shrub_litter)<-c("herb_meanC_gm2", "herb_sdC_gm2","shrub_meanC_gm2", "shrub_sdC_gm2","litter_meanC_gm2", "litter_sdC_gm2")
row.names(herb_shrub_litter)<-herb_agg_mean$Group.1
write.csv(herb_shrub_litter, file= "Y:/duveneck/MA_wetlands_carbon/litter/herb_shrub_litter_output_by_macroplot_type.csv")

