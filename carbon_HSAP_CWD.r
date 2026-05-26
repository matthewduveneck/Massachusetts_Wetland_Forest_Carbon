#example_fuels_data<-read.csv("Y:/duveneck/MA_wetlands_carbon/cwd/example_fuels.csv")
#example_tree_data<-read.csv("Y:/duveneck/MA_wetlands_carbon/cwd/example_treelist.csv")

#head(example_tree_data)

#https://esajournals.onlinelibrary.wiley.com/doi/10.1002/eap.1844
#journal above suggests 50% of coarse woody debris biomass is carbon.  That's what I used.
#Campbell, J. L., Green, M. B., Yanai, R. D., Woodall, C. W., Fraver, S., Harmon, M. E., ... & Domke, G. M. (2019). Estimating uncertainty in the volume and carbon storage of downed coarse woody debris. Ecological applications, 29(2), e01844.


library(BerkeleyForestsAnalytics)
library(dplyr)
library(tidyr)
MA_wet_fuel<-read.csv("Y:/duveneck/MA_wetlands_carbon/cwd/DWD_ma_wetlands_fuels.csv")
MA_wet_fuel$plot_type<-sub(paste0(".*","-"),"",MA_wet_fuel$plot)
MA_wet_fuel$site<-sub(paste0("-", ".*"), "", MA_wet_fuel$plot)
dummy_trees<-read.csv("Y:/duveneck/MA_wetlands_carbon/cwd/DWD_ma_wetlands_fuels_DUMMY_TREES.csv")
dummy_trees$site<-sub(paste0("-", ".*"), "", dummy_trees$plot)
head(dummy_trees)
head(MA_wet_fuel)
MA_wet_fuel


FWD <- FineFuels(tree_data = dummy_trees,
                 fuel_data = MA_wet_fuel,
                 units="imperial")
FWD





CF<-CoarseFuels(tree_data=dummy_trees, 
                fuel_data=MA_wet_fuel, 
                units="imperial",
                summed="yes")
CF

#1 ton/acre= 224.17 g/m2
CF$tree_car_gm2<-CF$load_cwd_ton_ac*224.27*.5 #call it a tree to match the next script that summarizes.
CF$plot_type<-sub(".*-", "", CF$plot) #separate plot type (e.g. farwet) from site plot.
#write.csv(CF, file="Y:/duveneck/MA_wetlands_carbon/data/cwd_output_by_plot.csv")
#aggregate(CF$tree_car_gm2, by=list(CF$plot_type), FUN="mean")


#####################################################

#Check out FWM with litter collection
litter_bags<-read.csv("Y:/duveneck/MA_wetlands_carbon/data/litter_output_by_plot.csv")
head(litter_bags)
litter_bags$sitelow<-tolower(litter_bags$site)

litter_bags$plot<-paste(litter_bags$sitelow, litter_bags$plot_type, sep="-")

head(FWD)
cbind(FWD$plot, litter_bags$plot)
mer<-merge(FWD, litter_bags, by="plot", all=T)
mer
out_plot1<-"C:/Users/mduve/Harvard University Dropbox/Matthew Duveneck/new_england/new_england_output_graphs/HSAP/bags_vs_line_intercept.jpg"
jpeg(file=out_plot1, units="in", width=8, height=6, res=300)

plot(mer$tree_car_gm2,mer$load_fwd_ton_ac*224.27*.5, pch=20, ylim=c(0,700), xlim=c(0,700),
     xlab="Litter quadrat sampling (g/m2)",
     ylab="line intercept estimate (g/m2)")

abline(a = 0, b = 1, col = "black", lwd = 1)
dev.off()
     