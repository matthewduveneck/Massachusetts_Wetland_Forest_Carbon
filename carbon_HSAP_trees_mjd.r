#Carbon Accounting from plots
#Matthew Duveneck based on Westfall et al. 2024
#A national-scale tree volume, biomass, and carbon modeling system for the United States
#DOI:	https://doi.org/10.2737/WO-GTR-104


Jenkins et al. 2004 table For hardwood vs. softwood belowground coarse root ratio.
https://doi.org/10.2737/NE-GTR-319


#7/1/2025
#12/15/2025
radius_tran<-58.5 #radius of transition plots (ft) NOTE DIFFERENT FOR SAPLINGS.
radius_far<-41.4 #radius of far plots (ft)  NOTE DIFFERENT FOR SAPLINGS.

equations_car<-read.csv("Y:/duveneck/MA_wetlands_carbon/WO-GTR-104-Supp1/Table S10a_fia_wood_c_frac_live.csv.csv") #Westfall (2024) supplemental
equations_agb<-read.csv("Y:/duveneck/MA_wetlands_carbon/WO-GTR-104-Supp1/Table S8a_total_biomass_coefs_spcd.csv")#Westfall (2024) supplemental
FIA_CODES<-read.csv("Y:/duveneck/MA_wetlands_carbon/data/FHM_Species_codes.csv")
FIA_CODES$LOWER_SPP<-tolower(FIA_CODES$COMMON_NAME)#This makes all common name letters lowercase for matching

trees<-read.csv("Y:/duveneck/MA_wetlands_carbon/data/trees_HSAP.csv")#all 6 sites X 4 macroplots sampled Autumn 2025.
trees$sp_lower1<-tolower(trees$SPECIES)#make all common name letters lowercase for matching
trees$sp_lower<-trimws(trees$sp_lower1, which="both")#trim white space before and after on species names.

#species_table<-table(trees$sp_lower)#species table for looking at most common species.
#dotchart(species_table[order(species_table)], pch=20, cex=1)
#dead_sub<-subset(trees, trees$LIVE_DEAD=="D")#only dead trees
live_trees<-subset(trees, trees$LIVE_DEAD=="L")#Only live trees
live_trees<-trees#put back all trees and use %cull to take a chunk of dead trees.
  for (t1 in 1: nrow(live_trees)){#for all trees #576 of them
    #t1<-1
    print(t1)
    tree_row<-live_trees[t1,]#subset single tree row of data.
    SPP_common<-tree_row$sp_lower  #species name.
    if(SPP_common=="swamp white oak"){SPP_common<-"white oak"}#replacement species for equation that exists.
    if(SPP_common=="fraxinus species"){SPP_common<-"white ash"} #replacement species for equation that exists (white ash more common than green).
    if(SPP_common=="red cedar"){SPP_common<-"eastern redcedar"} #replacement species for equation that exists.
    SP<-subset(FIA_CODES, FIA_CODES$LOWER_SPP==SPP_common)$FHM_SPECIES #species FIA code. numeric
    DIA<-tree_row$DBH_IN #DBH inches
    DBH_cm<-DIA*2.54
    HT<-tree_row$STEM_HEIGHT_FT#tree height feet
    CULL<-tree_row$PERCENT_DEAD/100 #percent dead converted to proportion
    DIV<-"210"# DIVISION  Divisions in Massachusetts (210 mostly and some M210) #assumed and lumped all to 210
    soft_TRUE<-SP<300#If species code less than 300, than softwood=true.
    hard_TRUE<-SP>=300#if species code is greater than or equal to 300, than hardwood =T.
    if(soft_TRUE==T){k<-9;cull_density_prop<-.92; a0<-(-1.5619); a1<-.6614} #table 1 in Westfall et al. 2024 and table 2 in Jenkins.
    if(hard_TRUE==T){k<-11;cull_density_prop<-.54; a0<-(-1.6911); a1<-.8160}#table 1 in Westfall et al. 2024 and table 2 in Jenkins
   # DECAYCD<-3 #Cull decay class from FIA  #Note sure how this is used.
#######################################################################################
#TABLE S8a
  AGB_COE1<-subset(equations_agb, equations_agb$SPCD==SP)# select species equation coefficients
  if(sum(AGB_COE1$DIVISION==DIV)==F){AGB_COE<-subset(AGB_COE1,AGB_COE1$DIVISION=="")}#select division coefficients
  if(sum(AGB_COE1$DIVISION==DIV)>0){AGB_COE<-subset(AGB_COE1,AGB_COE1$DIVISION==DIV)}#select division coefficients if none listed.
  #AGBpredicted=a * D^b *H^C
  SPP_MOD<-AGB_COE$model #model number
  if(SPP_MOD==1){AGB_predict<-AGB_COE$a*DIA^AGB_COE$b*HT^AGB_COE$c} # pounds of biomass (wood, bark, and branch (no foliage ))
  if(SPP_MOD==2 &DIA<k){AGB_predict<- AGB_COE$a*DIA^AGB_COE$b*HT^AGB_COE$c}# pounds of biomass (wood, bark, and branch (no foliage ))
  if(SPP_MOD==2 &DIA>=k){ AGB_predict<- AGB_COE$a*k^(AGB_COE$b-AGB_COE$b1)*DIA^AGB_COE$b1*HT^AGB_COE$c}# pounds of biomass (wood, bark, and branch (no foliage ))
  if(SPP_MOD==3){AGB_predict<- AGB_COE$a*DIA^AGB_COE$a1*(1-exp^(-AGB_COE$b*DIA))^AGB_COE$c1*HT^AGB_COE$c } #slash pine only. Not sure if equation is correct
  if(SPP_MOD==4){AGB_predict<- AGB_COE$a*DIA^AGB_COE$b *HT^AGB_COE$c*exp(-(AGB_COE$b1*DIA))}# pounds of biomass (wood, bark, and branch (no foliage ))
#Carbon from biomass table S10a
  CAR_COE<-subset(equations_car, equations_car$SPCD==SP) #subset species-specific carbon coeffient.
  tree_carbon_sub<-AGB_predict*(CAR_COE$fia.wood.c/100)#pounds of carbon. Should be roughly half of agb_predict.
  non_cull_component<-tree_carbon_sub*(1-CULL)#live (non cull carbon)
  cull_component<-(tree_carbon_sub*CULL)*cull_density_prop#cull or dead c in tree
  tree_carbon<-cull_component+non_cull_component #add dead and live c in tree.pounds.
  live_trees[t1,"cull_component_lbs"]<-cull_component#add to master tree table cull componnet
  live_trees[t1,"non_cull_component_lbs"]<-non_cull_component#add to master tree table non-cull componnet
  live_trees[t1,"tree_carbon_lbs"]<-tree_carbon#add to master tree table total carbon in lbs of tree

  ########Coarse root component
  root_ratio<-exp(a0+(a1/DBH_cm))
  print(root_ratio)
  root_carbon_lbs<-tree_carbon*root_ratio
  live_trees[t1,"root_carbon_lbs"]<-root_carbon_lbs#add to master tree table total carbon in lbs of tree
   }#end of tree loop
#plot(live_trees$DBH_IN, live_trees$tree_carbon_lbs ) #plots dbh vs carbon
live_trees$site_plot<-paste(live_trees$SITE, live_trees$MACROPLOT, sep="-")#combine site with plot
site_plot_car<-as.data.frame(aggregate(x=live_trees$tree_carbon_lbs, by=list(live_trees$site_plot), FUN="sum"))#summarize tree c by plot.
names(site_plot_car)<-c("site_plot", "sum_tree_c_lbs")#name table.
site_plot_car$tree_carbon_grams<-site_plot_car$sum_tree_c_lbs*453.592 #lbs to grams

site_plot_root_car<-as.data.frame(aggregate(x=live_trees$root_carbon_lbs, by=list(live_trees$site_plot), FUN="sum"))#summarize root c by plot.
names(site_plot_root_car)<-c("site_plot", "sum_root_c_lbs")#name table.
site_plot_car$root_carbon_grams<-site_plot_root_car$sum_root_c_lbs*453.592 #lbs to grams




SV_tran<-grepl("tran", site_plot_car$site_plot)#selection vector of transition plots (as different size.)
site_plot_car$radius<-(radius_tran*SV_tran)+(radius_far*!SV_tran)#put correct radius in each row.
site_plot_car$area_ft2<-pi*(site_plot_car$radius)^2 #calculate area of with pi r squared.
site_plot_car$area_corrected_ft2<-((site_plot_car$area_ft2*.5)*SV_tran)+(site_plot_car$area_ft2*!SV_tran)#take 1/2 of tran area for each plot (as half circle) and full circle area for far plots. By design each approximately 500 ft2.
site_plot_car$area_m2<-0.092903*site_plot_car$area_corrected_ft2#convert ft to m2
site_plot_car$tree_car_gm2<- site_plot_car$tree_carbon_grams/site_plot_car$area_m2#g c per plot to grams C per m2. 

site_plot_car$root_car_gm2<- -(site_plot_car$root_carbon_grams/site_plot_car$area_m2)#g c per plot to grams C per m2. Negative to show below ground
#sum the carbon in each plot (all trees in each plot) and then devide by area of each plot.
site_plot_car$plot_type<-sub(".*-", "", site_plot_car$site_plot) #separate plot type (e.g. farwet) from site plot.

plot_type_mean_c<-aggregate(site_plot_car$tree_car_gm2, by=list(site_plot_car$plot_type), FUN="mean")#calculate mean C density of each plot type.
plot_type_sd_c<-aggregate(site_plot_car$tree_car_gm2, by=list(site_plot_car$plot_type), FUN="sd")#calculate SD C density of each plot type.
ordered_mean<-plot_type_mean_c[c(2,4,3,1),] #order the plots farwet to far tran (for plotting)
ordered_sd<-plot_type_sd_c[c(2,4,3,1),]#order the plots farwet to far tran (for plotting)
ymin <- ordered_mean$x - ordered_sd$x #mean plus one SD.
ymax <- ordered_mean$x + ordered_sd$x#mean minus one SD
plot_ylim <- c(0, max(ymax) * 1.1)

bar_centers <- barplot(height = ordered_mean$x, #plot bar chart
                       names.arg = ordered_mean$Group.1, 
                       space=.75,
                       ylim = plot_ylim,
                       ylab = "Aboveground tree C g/m2",
                       main = "Mean of sites (n=6) and SD error bars")
box()
arrows(x0 = bar_centers, y0 = ymin, #add error bars
       x1 = bar_centers, y1 = ymax, 
       code = 3,          # Draws arrow heads at both ends (creates caps)
       angle = 90,        # Sets the angle of the cap lines
       length = 0.1,      # Controls the width of the caps in inches
       lwd = 1.5)         # Line width


#look at species differences
#separate each site with a plot.
# belowground roots.
##write.csv(site_plot_car, file= "Y:/duveneck/MA_wetlands_carbon/data/big_trees_output_by_plot.csv",row.names=F )
head(site_plot_car)
sapling_data<-read.csv( "Y:/duveneck/MA_wetlands_carbon/data/sapling_output_by_plot.csv")
head(sapling_data)
#sapling_data$sapling_car_gm2<-sapling_data$tree_car_gm2
names(sapling_data)[names(sapling_data) == "tree_car_gm2"] <- "sapling_car_gm2"


sapling_data$low_plot<-tolower(sapling_data$site_plot )
site_plot_car$low_plot<-tolower(site_plot_car$site_plot )
ord_sapling<-sapling_data[order(sapling_data$low_plot),]
ord_tree<-site_plot_car[order(site_plot_car$low_plot),]


sap_tree<-cbind(ord_tree, ord_sapling)
sap_tree$sap_tree_car_gm2<-sap_tree$tree_car_gm2+sap_tree$sapling_car_gm2
head(sap_tree)
##write.csv( sap_tree,"Y:/duveneck/MA_wetlands_carbon/data/tree_output_by_plot.csv",row.names=F)

root_sub<-subset(site_plot_car, select=c("site_plot", "root_car_gm2", "plot_type"))
root_sub
names(root_sub)[2]<-"tree_car_gm2"
#write.csv( root_sub,"Y:/duveneck/MA_wetlands_carbon/data/root_output_by_plot.csv",row.names=F )
