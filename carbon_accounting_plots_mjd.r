#Carbon Accounting from plots
#Matthew Duveneck based on Westfall et al. 2024
#7/1/2025
live_or_dead<-"L"
SP<-316#316#202#doug fir 316 red maple#Species code
DIA<-11.3 #INCHES
HT<-21 #FT
CULL<-.10 #Proportion of tree that is dead
DIV<-"M242" # DIVISION  Divisions in Massachusetts (210 mostly and some M210)
DECAYCD<-3 #Cull decay class from FIA (adjust cull_density_prop if not 3!!!)
#######################################################################################
soft_TRUE<-SP<300
hard_TRUE<-SP>=300
if(soft_TRUE==T){k<-9;cull_density_prop<-.92} #table 1 in Westfall et al. 2024
if(hard_TRUE==T){k<-11;cull_density_prop<-.54}#table 1 in Westfall et al. 2024

#TABLE S8a
#if(live_or_dead=="L"){
  equations_agb<-read.csv("Y:/duveneck/MA_wetlands_carbon/WO-GTR-104-Supp1/Table S8a_total_biomass_coefs_spcd.csv")
  AGB_COE1<-subset(equations_agb, equations_agb$SPCD==SP)# & equations_agb$DIVISION==DIV)
  if(sum(AGB_COE1$DIVISION==DIV)==F){AGB_COE<-subset(AGB_COE1,AGB_COE1$DIVISION=="")}
  if(sum(AGB_COE1$DIVISION==DIV)>0){AGB_COE<-subset(AGB_COE1,AGB_COE1$DIVISION==DIV)}
  #check model number~~~~~~~~~~~~!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
  #AGBpredicted=a * D^b *H^C
  SPP_MOD<-AGB_COE$model
  if(SPP_MOD==1){AGB_predict<-AGB_COE$a*DIA^AGB_COE$b*HT^AGB_COE$c} # pounds (wood, bark, and branch (no foliage ))
  if(SPP_MOD==2 &DIA<k){AGB_predict<- AGB_COE$a*DIA^AGB_COE$b*HT^AGB_COE$c}
  if(SPP_MOD==2 &DIA>=k){ AGB_predict<- AGB_COE$a*k^(AGB_COE$b-AGB_COE$b1)*DIA^AGB_COE$b1*HT^AGB_COE$c}
  if(SPP_MOD==3){AGB_predict<- AGB_COE$a*DIA^AGB_COE$a1*(1-exp^(-AGB_COE$b*DIA))^AGB_COE$c1*HT^AGB_COE$c } #slash pine only. Not sure if equation is correct
  if(SPP_MOD==4){AGB_predict<- AGB_COE$a*DIA^AGB_COE$b *HT^AGB_COE$c*exp(-(AGB_COE$b1*DIA))}
#}#end of live if
#Carbon from biomass table S10a
  equations_car<-read.csv("Y:/duveneck/MA_wetlands_carbon/WO-GTR-104-Supp1/Table S10a_fia_wood_c_frac_live.csv.csv")
  CAR_COE<-subset(equations_car, equations_car$SPCD==SP)
  tree_carbon_sub<-AGB_predict*(CAR_COE$fia.wood.c/100)#pounds


non_cull_component<-tree_carbon_sub*(1-CULL)
cull_component<-(tree_carbon_sub*CULL)*cull_density_prop
tree_carbon<-cull_component+non_cull_component

tree_carbon #c pounds

#DEAD TREES NEXT.
#add reduction for cull dead trees.

#subset(equations_car, equations_car$SPCD==802)

