#Carbon Accounting from plots
#Matthew Duveneck 1/30/2026
options(scipen = 999)

#Prep soils data

soil_raw<-read.csv("Y:/duveneck/MA_wetlands_carbon/data/Whole_pit_stocks_R2.csv")
head(soil_raw)
summary(soil_raw)
soil_only<-subset(soil_raw, !soil_raw$Pit_depth_cm=="Duff")
soil_only_ag<-aggregate(soil_only$whole_pit_stock_g_per_m2, by=list(soil_only$Location), FUN="mean")
ordered_mean_soil<-soil_only_ag[c(2,4,3,1),] #order the plots farwet to far tran (for plotting)

duff_only<-subset(soil_raw, soil_raw$Pit_depth_cm=="Duff")
duff_only_ag<-aggregate(duff_only$whole_pit_stock_g_per_m2, by=list(duff_only$Location), FUN="mean")
ordered_mean_duff<-duff_only_ag[c(2,4,3,1),] #order the plots farwet to far tran (for plotting)

AGC_components<-c("root", "litter","herb","cwd","shrub","tree")
plot_type_labels<-c("FarWet", "TranWet", "TranUp", "FarUp")

group_df_mean<-NULL
group_df_sd<-NULL
table_figure<-NULL
for (A1 in 1: length(AGC_components)){
  AC<-AGC_components[A1]
  print(AC)
  AGC_file<-read.csv(paste0("Y:/duveneck/MA_wetlands_carbon/data/",AC,"_output_by_plot.csv"))
  
table_figure1<-cbind(AGC_file$site, AGC_file$plot_type, AGC_file$tree_car_gm2)
table_figure2 <- table_figure1[order(table_figure1[,1], table_figure1[,2]), ]
table_figure<-cbind(table_figure, as.numeric(table_figure2[,3]))
      
  mean_plot_type<- aggregate(AGC_file$tree_car_gm2, by=list(AGC_file$plot_type), FUN="mean")
  sd_plot_type<- aggregate(AGC_file$tree_car_gm2, by=list(AGC_file$plot_type), FUN="sd")
 ordered_mean<-mean_plot_type[c(2,4,3,1),] #order the plots farwet to far tran (for plotting)
 ordered_sd<-sd_plot_type[c(2,4,3,1),]#order the plots farwet to far tran (for plotting)
  
  group_df_mean<-cbind(group_df_mean, ordered_mean$x)
  group_df_sd<-cbind(group_df_sd, ordered_sd$x)
}

round((group_df_mean/rowSums(group_df_mean))*100,2)


table_figure3<-abs(table_figure)
colnames(table_figure3)<-AGC_components

table_figure_final<-cbind(table_figure2[,1:2], table_figure3)

head(table_figure_final)
head( soil_only)
#write.csv(table_figure_final, file="C:/Users/mduve/Harvard University Dropbox/Matthew Duveneck/new_england/new_england_output_graphs/HSAP/output_table2.csv")
  colnames(group_df_mean)<-AGC_components
  group_df_mean
  ###rownames(group_df_mean)<-ordered_mean$Group.1
  rownames(group_df_mean)<-plot_type_labels
  colnames(group_df_sd)<-AGC_components
  ###rownames(group_df_sd)<-ordered_mean$Group.1
  rownames(group_df_sd)<-plot_type_labels
  
  
#comp_colors<-c("indigo","cyan", "purple","orange", "blue", "green", "darkgreen")
#comp_colors<- c('#CC6677', '#332288', '#DDCC77', '#117733', '#88CCEE', '#882255')#, '#44AA99')#, '#999933', '#AA4499') 
comp_colors<-c("gray28","#234587","grey", "#537937","#3993BF", "#1A8D86",   "#AD6027", "#6B4A1C")


#comp_colors<-c("purple", "blue", "green", "cyan")
par(mfrow=c(1,1))
out_plot1<-"C:/Users/mduve/Harvard University Dropbox/Matthew Duveneck/new_england/new_england_output_graphs/HSAP/full_set_agc5_26A.jpg"
jpeg(file=out_plot1, units="in", width=8, height=6, res=300)
#plot_ylim <- c(-20000, max(group_df_mean) * 1.1)
plot_ylim <- c(-20000, 20000)
par(mar=c(4,4,3,7))
#group_df_mean[,"root"]<-group_df_mean[,"root"]*-1
# Get the stacked barplot
ABOVEGROUND_TOTAL<-t(group_df_mean[,2:6])

bp<-barplot(t(group_df_mean[,2:6]), 
        col= comp_colors[4:8] , 
        border="white", 
        space=0.04, 
        font.axis=2, 
        xlab="",
        ylim = plot_ylim,
        ylab = "C g/m2",
        main = "Mean of sites (n=6)",
        axes=F)
axis(2, at= seq(-20000,20000, by=5000 ),labels = abs(seq(-20000,20000, by=5000)))
abs_root<-abs(group_df_mean[,"root"])
neg_root_carbon<-as.numeric(t(-abs_root))

#barplot(neg_root_carbon,
#        border="white", 
#        space=0.04, 
#        font.axis=2, 
#        add=T,
#        col=comp_colors[1],
#        axes=F)
################
##soil below:
duff<-(-ordered_mean_duff$x)
soil<-(-ordered_mean_soil$x)



below_ground_all<-rbind(duff, neg_root_carbon, soil)
below_ground_all
ABOVEGROUND_TOTAL<-t(group_df_mean[,2:6])
ABOVE_BELOW_ALL<-rbind(ABOVEGROUND_TOTAL, -(below_ground_all))
ABOVE_BELOW_TOT<-colSums(ABOVE_BELOW_ALL)
text(x=bp,y=colSums(ABOVEGROUND_TOTAL)+600,labels= format(round(ABOVE_BELOW_TOT,0),big.mark="," ))

barplot(below_ground_all,
        border="white", 
        space=0.04, 
        font.axis=2, 
        add=T,
        col=comp_colors[3:1],
        axes=F)
abline(a=0, b=0)

right_edge <- par("usr")[2] 
top_edge <- par("usr")[4]

legend(right_edge, top_edge,c(rev(AGC_components[2:6]),"duff","root", "soil"), col=rev(comp_colors), pch=15, cex=1.5, inset=-.2, xpd = T,bty = "n")
dev.off()

##########################################################################
#separate component plotting
par(mfrow=c(1,1))
par(mar=c(2,2,2,2))
par(oma=c(2,2,2,2))


group_df_mean<-abs(group_df_mean) #make roots positive for below plotting
my_component_colors_only<-c("#234587",  "#537937", "#3993BF", "#1A8D86", "#AD6027", "#6B4A1C")
for (co1 in 1:length(AGC_components)){
  
  co<-AGC_components[co1]
  print(co)
  out_plot2<-paste0("C:/Users/mduve/Harvard University Dropbox/Matthew Duveneck/new_england/new_england_output_graphs/HSAP/separate_agc5_26",co,".jpg")
  jpeg(file=out_plot2, units="in", width=9, height=6, res=300)
  
  

co_carbon<-subset(group_df_mean, select=co)
ordered_sd<-subset(group_df_sd,select=co)
ymin <- co_carbon - ordered_sd #mean plus one SD.
ymax <- co_carbon + ordered_sd#mean minus one SD
plot_ylim1<-c(0, max(ymax) * 1.1)

bar_centers1 <- barplot(height = t(co_carbon), #plot bar chart
                       names.arg = rownames(co_carbon), 
                       space=.75,
                       ylim = plot_ylim1,
                       ylab = paste0(co,"  C g/m2"),
                       main = paste0(co), 
                       add=F,
                       col=my_component_colors_only[co1],
                       cex.names=.8)#,
plot_addition<-max(co_carbon)/40
plot_additions<-c(200,20,5,80,10,600)
plot_addition<-plot_additions[co1]
text(x=bar_centers1+.25,y=co_carbon+plot_addition,labels= format(round(co_carbon,0),big.mark=","))



abline(a=0, b=0)
box()
arrows(x0 = bar_centers1, y0 = ymin, #add error bars
       x1 = bar_centers1, y1 = ymax, 
       code = 3,          # Draws arrow heads at both ends (creates caps)
       angle = 90,        # Sets the angle of the cap lines
       length = 0.05,      # Controls the width of the caps in inches
       lwd = 1)         # Line width


mtext("Mean of sites (n=6 with SD error bars", side=3, line=0, outer=T)
mtext("Carbon g/m2", side=2, line=0, outer=T)
dev.off()
}
