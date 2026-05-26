#litter and other destructive biomass samples vs. robel pole
#Matthew Duveneck 2/11/2026
#quadrat=.5mX.5m
#library(tidyr) #needed for "complete" function below.
data_FULL<-read.csv("Y:/duveneck/MA_wetlands_carbon/litter/HSAP_Vegetation_Weights_compiled.csv")

data<-subset(data_FULL, !(data_FULL$SITE=="Lyman"&data_FULL$QUADRAT_DIST_FT==24)) #remove extra quadrats to be consistant.
data[is.na(data)]<-0#turn NA's into zeros.
data$data_tot<-(data$BAG1_DRY_G+data$bag.2.wet.mass..g.)-data$EMPTY_BAG_G #add multiple bags per quadrant and subtract empty bag.
data$data_tot[data$data_tot<0]<-0#make data zero if less than zero (empty bag only) from no collection sites.

robel_pole_data<-read.csv("Y:/duveneck/MA_wetlands_carbon/litter/robel_pole_consolidated_sites.csv")
robel_pole_data$lower_plot<-tolower(robel_pole_data$Macroplot) 
robel_pole_data$lower_site<-tolower(robel_pole_data$Site)
robel_pole_data$mean_obstruction_in<-rowMeans(cbind(robel_pole_data$N_obstruct_in,robel_pole_data$E_obstruct_in,robel_pole_data$S_obstruct_in,robel_pole_data$W_obstruct_in))


data$site_lower<-tolower(data$SITE)
sites<-unique(data$site_lower)
plot_types<-unique(data$MACROPLOT)
veg_types<-c("shrub", "herb")
big_DF<-NULL
  for (v1 in 1: length(veg_types)){
    v<-veg_types[v1]
    data_v<-subset(data, data$TYPE==v)
      for (s1 in 1: length(sites)){
        s<-sites[s1]
        site_sub_data<-subset(data_v, data_v$site_lower==s)
          for (p1 in 1: length(plot_types)){
            p<-plot_types[p1]
            print(c(s,p, v))
            plot_sub_data<-subset(site_sub_data, site_sub_data$MACROPLOT==p)
            robel_sub<-subset(robel_pole_data, robel_pole_data$lower_site==s&robel_pole_data$lower_plot==p)
            azimuths<-unique(robel_sub$Transect_Azimuth)
        for (z1 in 1: length(azimuths)){
          z<-azimuths[z1]
          z_sub_robel<-subset(robel_sub, robel_sub$Transect_Azimuth==z)
          z_sub_data<-subset(plot_sub_data, plot_sub_data$TRANSECT==z)
          quadrats<-unique(z_sub_robel$QUADRAT_DIST_FT)
            for (q1 in 1: length(quadrats)){
            q<-quadrats[q1] 
            robel_q<-subset(z_sub_robel, z_sub_robel$QUADRAT_DIST_FT==q)
            destruct_q<-subset(z_sub_data, z_sub_data$QUADRAT_DIST_FT==q)
     
  #nrow(robel_q)          
  #nrow(destruct_q)              

   #  rows<-cbind(robel_q$lower_site, robel_q$lower_plot, robel_q$QUADRAT_DIST_FT, robel_q$Transect_Azimuth, robel_q$mean_obstruction_in ,destruct_q$site_lower, destruct_q$MACROPLOT , destruct_q$QUADRAT_DIST_FT, destruct_q$TRANSECT,destruct_q$TYPE , destruct_q$data_tot)

      if(nrow(robel_q)==nrow(destruct_q)){
        rows<-cbind(robel_q, destruct_q)
      big_DF<-rbind(big_DF, rows)
  }
     }
    }
    }
}
  }

head(big_DF)
out_plot1<-"C:/Users/mduve/Harvard University Dropbox/Matthew Duveneck/new_england/new_england_output_graphs/HSAP/robel_pole.jpg"
jpeg(file=out_plot1, units="in", width=8, height=6, res=300)
par(mfrow=c(2,2))
shrub_big_DF<-subset(big_DF, big_DF$TYPE =="shrub")
plot(shrub_big_DF$mean_obstruction_in*2.54,shrub_big_DF$data_tot*4*.5, pch=20, xlab= "Mean Robel Pole Obstruction (cm)", ylab="Destructive Shrub Carbon (g/m2)" )
plot(shrub_big_DF$Live_tree_shrub_cover_.,shrub_big_DF$data_tot*4*.5, pch=20,xlab= "% tree/shrub cover", ylab="Destructive Shrub Carbon (g/m2)" )



herb_big_DF<-subset(big_DF, big_DF$TYPE =="herb")
plot(herb_big_DF$mean_obstruction_in*2.54,herb_big_DF$data_tot*4*.5, pch=20, xlab= "Mean Robel Pole Obstruction (cm)", ylab="Destructive Herb Carbon (g/m2)" )
plot(herb_big_DF$Live_tree_shrub_cover_.,herb_big_DF$data_tot*4*.5, pch=20,xlab= "% tree/shrub cover", ylab="Destructive Herb Carbon (g/m2)" )

dev.off()

# 
# site_agg<-as.data.frame(aggregate(data$data_tot, by=list(data$SITE, data$MACROPLOT, data$TYPE), FUN="sum"))
# names(site_agg)<-c("site", "plot_type", "TYPE", "biomass_g_2quadrats")  
# site_agg$tree_car_gm2<-site_agg$biomass_g_2quadrats*2*.5#grams of biomass per two quadrats to grams of CARBON  per m2.
# #write.csv(site_agg, file= "Y:/duveneck/MA_wetlands_carbon/litter/herb_shrub_litter_output_by_plot.csv")
# 
# herb<-subset(site_agg, site_agg$TYPE=="herb")
# write.csv(herb, file= "Y:/duveneck/MA_wetlands_carbon/data/herb_output_by_plot.csv")
# herb_agg_mean<-aggregate(herb$tree_car_gm2, by=list(herb$site), FUN="mean")
# herb_agg_sd<-aggregate(herb$tree_car_gm2, by=list(herb$site), FUN="sd")
# shrub<-subset(site_agg, site_agg$TYPE=="shrub")
# write.csv(shrub, file= "Y:/duveneck/MA_wetlands_carbon/data/shrub_output_by_plot.csv")
# 
# shrub_agg_mean<-aggregate(shrub$tree_car_gm2, by=list(shrub$site), FUN="mean")
# shrub_agg_sd<-aggregate(shrub$tree_car_gm2, by=list(shrub$site), FUN="sd")
# litter<-subset(site_agg, site_agg$TYPE=="litter")
# write.csv(litter, file= "Y:/duveneck/MA_wetlands_carbon/data/litter_output_by_plot.csv")
# 
# litter_agg_mean<-aggregate(litter$tree_car_gm2, by=list(litter$site), FUN="mean")
# litter_agg_sd<-aggregate(litter$tree_car_gm2, by=list(litter$site), FUN="sd")
# herb_shrub_litter<-cbind(herb_agg_mean$x, herb_agg_sd$x,shrub_agg_mean$x, shrub_agg_sd$x,litter_agg_mean$x, litter_agg_sd$x)
# colnames(herb_shrub_litter)<-c("herb_meanC_gm2", "herb_sdC_gm2","shrub_meanC_gm2", "shrub_sdC_gm2","litter_meanC_gm2", "litter_sdC_gm2")
# row.names(herb_shrub_litter)<-herb_agg_mean$Group.1
# write.csv(herb_shrub_litter, file= "Y:/duveneck/MA_wetlands_carbon/litter/herb_shrub_litter_output_by_macroplot_type.csv")
# 
