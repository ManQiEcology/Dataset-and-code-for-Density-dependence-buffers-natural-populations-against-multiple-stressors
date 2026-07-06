rm(list=ls())

library(readxl)
library(lubridate)
library(ggplot2) 
library(caret) 
library(Rmisc)
library(tidyr)

setwd(here())
plant_drought<-read_excel("Data/drought and herbivory control exp.xlsx",sheet = "plant and crab status of plot")
plant_drought$Crab_Salt<-plant_drought$Treatment
plant_drought <- separate(plant_drought, 
                         col = Treatment, 
                         into = c("Crab", "Salt"), 
                         sep = ",\\s*")  # comma + optional space
plant_drought$Crab<-factor(plant_drought$Crab, levels = unique(plant_drought$Crab))
plant_drought$Salt<-factor(plant_drought$Salt, levels = unique(plant_drought$Salt))


plant_drought$Site<-factor(plant_drought$Site,levels = unique(plant_drought$Site))
plant_drought<-plant_drought[-1,]
plant_drought$Month<-factor(month(ymd(plant_drought$Month)),levels = unique(month(ymd(plant_drought$Month))))
plant_drought_sep<-subset(plant_drought,plant_drought$Month==9 
                          #& plant_drought$Site!="Mid marsh" 
                          #& plant_drought$Salt!="Salt addition"
                            )


plant_drought_sep$`Aboveground Biomass-alive`<-as.numeric(plant_drought_sep$`Aboveground Biomass-alive`)
plant_drought_sep$`Belowground Biomass-alive`<-as.numeric(plant_drought_sep$`Belowground Biomass-alive`)

plant_drought_sep$`biomass per ind_obsv`<-(plant_drought_sep$`Aboveground biomass (g)`+
                                             plant_drought_sep$`Belowground bioamss (g)`)/
                                             plant_drought_sep$`S.s alive seedling No./0.25m2`
plant_drought_sep$`S.s alive seedling No./m2`<-plant_drought_sep$`S.s alive seedling No./0.25m2`*1/0.25


  ind_biomass<-summarySE(data=plant_drought_sep,"biomass per ind_obsv",
                     groupvars=c("Site","Crab"),
                     conf.interval = 0.95, na.rm = T) 

  plantNo<-summarySE(data=plant_drought_sep,"S.s alive seedling No./m2",
                  groupvars=c("Site","Crab"),
                  conf.interval = 0.95, na.rm = T ) 

  # Merge data by Site and Treatment
  summary_data <- merge(ind_biomass[, c("Site", "Crab", "biomass per ind_obsv", "se")],
                        plantNo[, c("Site", "Crab", "S.s alive seedling No./m2", "se")],
                        by = c("Site", "Crab"),
                        suffixes = c("_biomass", "_density"))
  
  # Remove rows with NA (zero replicates)
  summary_data <- na.omit(summary_data) 
  
  # Add log-transformed values for plotting
  summary_data$log_density <- log10(summary_data$`S.s alive seedling No./m2`)
  summary_data$log_biomass <- log10(summary_data$`biomass per ind_obsv`)
  summary_data$log_se_biomass <- summary_data$se_biomass / (summary_data$`biomass per ind_obsv` * log(10))
  summary_data$log_se_density <- summary_data$se_density / (summary_data$`S.s alive seedling No./m2` * log(10))

  
  LogBvsLogN_droughtv1 <- LogBvsLogN +
    geom_point(data = summary_data,
               aes(x = log_density, 
                   y = log_biomass,
                   fill = Site,
                   shape = Crab),
               color = "black",       # border color
               size = 4,
               stroke = 1.2) +        # border thickness
    scale_shape_manual(values = c(21, 22, 23, 24)) +  # ensure shapes allow fill
    geom_errorbar(data = summary_data,
                  aes(x = log_density,
                      ymin = log_biomass - log_se_biomass,
                      ymax = log_biomass + log_se_biomass),
                  width = 0.05, 
                  color = "darkgrey") +
    geom_errorbarh(data = summary_data,
                   aes(y = log_biomass,
                       xmin = log_density - log_se_density,
                       xmax = log_density + log_se_density),
                   height = 0.05, 
                   color = "darkgrey")
  
  LogBvsLogN_drought_v2 <- LogBvsLogN +
    geom_point(data = plant_drought_sep,
               aes(x = log10(`S.s alive seedling No./m2`), 
                   y = log10(`biomass per ind_obsv`),
                   fill = Site,
                   shape = Crab),
               color = "black",       # border color
               size = 4,
               stroke = 1.2) +        # border thickness
    scale_shape_manual(values = c(21, 22, 23, 24))  # ensure shapes allow fill

  LogBvsLogN_drought_v3 <- LogBvsLogN +
    geom_point(data = plant_drought_sep,
               aes(x = log10(`S.s alive seedling No./m2`), 
                   y = log10(`biomass per ind_obsv`),
                   fill = Site,
                   shape = Crab_Salt),
               color = "black",       # border color
               size = 4,
               stroke = 1.2) +        # border thickness
    scale_shape_manual(values = c(21, 22, 23, 24))  # ensure shapes allow fill  
  
################################################################################
#Non_used code
  
  
  
  
  
  tiff("EOY aboveground biomass.tiff", unit="in",width = 4, height =3, res= 600,pointsize = 14 )
  
  library(ggplot2)
  pd=position_dodge(.6)
  ggplot(abv_biomass,
         aes(x = `Site`, y = `Aboveground biomass (g/m2)`,fill = Treatment,color=Treatment)) + 
    ylim(0,400)+
    geom_bar(stat="identity", position = "dodge", width = 0.7, show.legend = TRUE) +
    geom_errorbar(aes(ymax=`Aboveground biomass (g/m2)`+se, ymin=`Aboveground biomass (g/m2)`-se),
                  width=0.2, size=0.4, color="black",position = pd)  +
       labs(x = "Location",
         y = expression("EOY aboveground biomass (g/m"^2*")")) +
    theme_bw()  +
    theme(panel.grid.major = element_blank(),
          panel.grid.minor = element_blank(),
          panel.border = element_rect(colour="black")
    )
  
  dev.off()
  
  tiff("EOY Indiviudal number.tiff", unit="in",width = 4, height =3, res= 600,pointsize = 14 )
  
  library(ggplot2)
  pd=position_dodge(.6)
  ggplot(plantNo,
         aes(x = `Site`, y = `S.s alive seedling No./m2`,fill = Treatment,color=Treatment)) + 
    ylim(0,400)+
    geom_bar(stat="identity", position = "dodge", width = 0.7, show.legend = TRUE) +
    geom_errorbar(aes(ymax=`S.s alive seedling No./m2`+se, ymin=`S.s alive seedling No./m2`-se),
                  width=0.2, size=0.4, color="black",position = pd)  +
    labs(x = "Location",
         y = expression("Number of \nsurvived indiviudals/m"^2*")")) +
    theme_bw()  +
    theme(panel.grid.major = element_blank(),
          panel.grid.minor = element_blank(),
          panel.border = element_rect(colour="black")
    )
  dev.off() 
  
  tiff("EOY biomass per individual.tiff", unit="in",width = 4, height =3, res= 600,pointsize = 14 )
  library(ggplot2)
  pd=position_dodge(.6)
  ggplot(individual_biomass,
         aes(x = `Site`, y = `individual_biomass`,fill = Treatment,color=Treatment)) + 
    ylim(0,5)+
    geom_bar(stat="identity", position = "dodge", width = 0.7, show.legend = TRUE) +
    geom_errorbar(aes(ymax=`individual_biomass`+se, ymin=`individual_biomass`-se),
                  width=0.2, size=0.4, color="black",position = pd)  +
    labs(x = "Location",
         y = expression("Biomass (g) per individual")) +
    theme_bw()  +
    theme(panel.grid.major = element_blank(),
          panel.grid.minor = element_blank(),
          panel.border = element_rect(colour="black")
    )
  
  dev.off()  
  #survival rate throughout the year
  plant_may<-subset(plant,plant$Month==5)
  plant_sep<-subset(plant,plant$Month==9)
  plant_sep$Treatment<-rep(c(rep("Crab exclusion",10),rep("Crab control",10)),3)
  plant_sep$survival<-(1-(plant_may$`S.s alive seedling No./0.25m2`-
                         plant_sep$`S.s alive seedling No./0.25m2`)/plant_may$`S.s alive seedling No./0.25m2`)*100
  survival_rate<-summarySE(data=plant_sep,"survival",
                           groupvars=c("Site","Treatment"),
                           conf.interval = 0.95, na.rm = T ) 
  tiff("survival rate.tiff", unit="in",width = 4, height =3, res= 600,pointsize = 14 )
  library(ggplot2)
  pd=position_dodge(.6)
  ggplot(survival_rate,
         aes(x = `Site`, y = survival,fill = Treatment, color=Treatment)) + 
    ylim(0,100)+
    geom_bar(stat="identity", position = "dodge", width = 0.7, show.legend = TRUE) +
    geom_errorbar(aes(ymax=`survival`+se, ymin=`survival`-se),
                  width=0.2, size=0.4, color="black",position = pd)  +
    labs(x = "Location",
         y = expression("Survival rate (%)")) +
    theme_bw()  +
    theme(panel.grid.major = element_blank(),
          panel.grid.minor = element_blank(),
          panel.border = element_rect(colour="black")
    )
  dev.off()  
  
  
  # Visualize the predicted vs. actual biomass
   ggplot(data = test_data, aes(x = biomass, y = predictions)) +
    geom_point() +
    geom_abline(color = "red") +
    labs(x = "Actual Biomass", y = "Predicted Biomass") +
    ggtitle("Actual vs. Predicted Biomass")
#5.2 plot the density-biomass curve
   plant<-read_excel("D-Ss density dependent experient.xlsx",sheet = "Plant")
   plant<-subset(plant, is.na(Site)!=TRUE)
   plant$Treatment<-plant$`DnstyTrtmt(0.0625m2)`
   plant$Treatment<-factor(plant$`Treatment`, levels = unique(plant$`Treatment`))
   plant$Site<-factor(plant$Site,levels = unique(plant$Site))
   
   plot(dsty$`S.s alive seedling No./0.0625m2`, biomass$`biomass per ind`)
   BN<-data.frame(Site=biomass$Site,
                  Treatment=biomass$Treatment,
                  Month=biomass$Month,
                  M_biomass=biomass$`biomass per ind`,
                  M_biomass_se=biomass$se,
                  Density=dsty$`S.s alive seedling No./0.0625m2`,
                  Density_se=dsty$se)
   
   BN_hm<-subset(BN, Site=="High marsh")
   BN_hm_2<-subset(BN_hm,Treatment==2)
   BN_hm_4<-subset(BN_hm,Treatment==4)
   BN_hm_8<-subset(BN_hm,Treatment==8)
   BN_hm_16<-subset(BN_hm,Treatment==16)
   BN_hm_32<-subset(BN_hm,Treatment==32)
   BN_mm<-subset(BN,Site=="Mid marsh")
   BN_mm_2<-subset(BN_mm,Treatment==2)
   BN_mm_4<-subset(BN_mm,Treatment==4)
   BN_mm_8<-subset(BN_mm,Treatment==8)
   BN_mm_16<-subset(BN_mm,Treatment==16)
   BN_mm_32<-subset(BN_mm,Treatment==32)
   BN_lm<-subset(BN,Site=="Low marsh")
   BN_lm_2<-subset(BN_lm,Treatment==2)
   BN_lm_4<-subset(BN_lm,Treatment==4)
   BN_lm_8<-subset(BN_lm,Treatment==8)
   BN_lm_16<-subset(BN_lm,Treatment==16)
   BN_lm_32<-subset(BN_lm,Treatment==32)

#_______________________________________________________________________________
#plot the self-thinning curve of S. salsa at different zone of marsh
   tiff("B-N diagram of S.salsa.tiff",  unit="in",width =3, height =3, res= 600,
        pointsize = 14)
   P<-ggplot(BN,fill=Site)+
     geom_point(aes(x=log(Density*16), y=log(M_biomass*16),fill=Site,colour=Site), 
                shape=16, size=1)+
     geom_smooth(aes(x=log(Density*16), y=log(M_biomass*16), colour=Site, fill=Site),
                 method = "lm", formula = y ~ poly(x, 1))+
     #geom_smooth(aes(x=log(Density), y=log(M_biomass), se = FALSE,color="Black",span = 0.3,method = "lm",  formula = y ~ poly(x, 1))+
     scale_linetype_manual(values=c("dashed"))+
     xlab("logN")+
     ylab("logB")+
     theme_bw()+
     theme(panel.grid.major = element_blank(),
           panel.grid.minor = element_blank())
   P+theme(legend.position = c(0.75, 0.75),
           legend.background = element_rect(fill='transparent'))
   dev.off()
#_______________________________________________________________________________
#plot the trajectory of plant stand at each zone
   tiff("Trajactory of plant diagram of S.salsa.tiff",  unit="in",width=4, 
        height =4, res= 600,pointsize = 14)
   P<-ggplot(BN,fill=Site)+
     geom_point(aes(x=log(Density), y=log(M_biomass),
                    fill=Treatment,colour=Treatment),
                shape=1, size=1)+
     geom_line(aes(x=log(Density), y=log(M_biomass),
                   fill=Treatment,colour=Treatment),  
               size=0.5)+
     geom_smooth(aes(x=log(Density), y=log(M_biomass)),
                 method = "lm", formula = y ~ poly(x, 1))+
     #geom_smooth(aes(x=log(Density), y=log(M_biomass), se = FALSE,color="Black",span = 0.3,method = "lm",  formula = y ~ poly(x, 1))+
     #scale_linetype_manual(values=c("dashed"))+
     xlab("logN")+
     ylab("logB")
     
     P+facet_grid(rows = vars(Site),scales="free")+
     theme_bw()+
     theme(panel.grid.major = element_blank(),
           panel.grid.minor = element_blank())
   dev.off()
   
   #get the regression equation in "response to inundation.tiff"
   #high marsh
   model_hm <- lm(data=BN_hm,formula=log(M_biomass) ~ poly(Density,1))
   summary(model_hm)
   #mid marsh
   model_mm <- lm(data=BN_mm,formula=log(M_biomass) ~ poly(Density,1))
   summary(model_mm)
   #low marsh
   model_lm <- lm(data=BN_lm,formula=log(M_biomass) ~ poly(Density,1))
   summary(model_lm)
  #_____________________________________________________________________________
   #plot the self-thinning curve of S. salsa at different zone of marsh with data at each quadrat
   tiff("B-N diagram of S.salsa quadrat level.tiff",  unit="in",width =3, height =3, res= 600,
        pointsize = 14)
   P<-ggplot(plant,fill=Site)+
     geom_point(aes(x=log(`S.s alive seedling No./0.0625m2`), y=log(`biomass per ind`),fill=Site,colour=Site), 
                shape=16, size=1)+
     geom_smooth(aes(x=log(`S.s alive seedling No./0.0625m2`), y=log(`biomass per ind`), colour=Site, fill=Site),
                 method = "lm", formula = y ~ poly(x, 1))+
     #geom_smooth(aes(x=log(Density), y=log(M_biomass), se = FALSE,color="Black",span = 0.3,method = "lm",  formula = y ~ poly(x, 1))+
     scale_linetype_manual(values=c("dashed"))+
     xlab("logN")+
     ylab("logB")+
     theme_bw()+
     theme(panel.grid.major = element_blank(),
           panel.grid.minor = element_blank())
   P+theme(legend.position = c(0.8, 0.78),
           legend.background = element_rect(fill='transparent'))
   dev.off()
   #_______________________________________________________________________________
   #plot the trajectory of plant stand at each zone at quadrat level
   tiff("Trajactory of plant diagram of S.salsa quadrat level.tiff",  unit="in",width=4, 
        height =4, res= 600,pointsize = 14)
   P<-ggplot(plant,fill=Site)+
     geom_point(aes(x=log(`S.s alive seedling No./0.0625m2`), y=log(`biomass per ind`),
                    fill=Treatment,colour=Treatment),
                shape=1, size=1)+
     geom_line(aes(x=log(`S.s alive seedling No./0.0625m2`), y=log(`biomass per ind`),
                   fill=Treatment,colour=Treatment),  
               size=0.5)+
     geom_smooth(aes(x=log(`S.s alive seedling No./0.0625m2`), y=log(`biomass per ind`)),
                 method = "lm", formula = y ~ poly(x, 1))+
     #geom_smooth(aes(x=log(Density), y=log(M_biomass), se = FALSE,color="Black",span = 0.3,method = "lm",  formula = y ~ poly(x, 1))+
     #scale_linetype_manual(values=c("dashed"))+
     xlab("logN")+
     ylab("logB")
   
   P+facet_grid(rows = vars(Site),scales="free")+
     theme_bw()+
     theme(panel.grid.major = element_blank(),
           panel.grid.minor = element_blank())
   dev.off()
   #_____________________________________________________________________________
   #plot the population biomass and productivity 
  plant$Site<-factor(plant$Site,levels = unique(plant$Site))
  data<-subset(plant,is.na(plant$`Aboveground biomass_dry (g/0.0625m2)`)!=TRUE)
  data$density<-as.numeric(as.vector(data$`DnstyTrtmt(0.0625m2)`))
  data$biomass<-data$`Aboveground biomass_dry (g/0.0625m2)`+data$`Belowground biomass_dry (g/0.0625m2)`
  data$productivity<-data$`Seed No./0.0625m2`

tiff("biomass-initial density.tiff",  unit="in",width =3, height =3, res= 600,
     pointsize = 14)
P<-ggplot(data,fill=Site)+
  geom_point(aes(x=density, y=biomass,fill=Site,colour=Site), 
             shape=16, size=1)+
  geom_smooth(aes(x=density, y=biomass, colour=Site, fill=Site),
              method = "lm", formula = y ~ log(x))+
    xlab("Initial seedling density")+
    ylab("Biomass (g/0.0625)")

P+theme_bw()+
  theme(legend.position = c(0.7, 0.75),
          legend.background = element_rect(fill='transparent'))+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank())
dev.off()

tiff("productivity-initial density.tiff",  unit="in",width =3, height =3, res= 600,
     pointsize = 14)
P<-ggplot(data,fill=Site)+
  geom_point(aes(x=density, y=productivity,fill=Site,colour=Site), 
             shape=16, size=1)+
  geom_smooth(aes(x=density, y=productivity, colour=Site, fill=Site),
              method = "lm", formula = y ~ log(x))+
  xlab("Initial seedling density")+
  ylab("Seeds number (/0.0625)")

P+theme_bw()+
  theme(legend.position = c(0.7, 0.75),
        legend.background = element_rect(fill='transparent'))+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank())
dev.off()
#_______________________________________________________________________________
#population biomass and end of year density
data$enddensity<-data$`S.s alive seedling No./0.0625m2`
data<-subset(data,data$enddensity!=0)
tiff("biomass-EOY density.tiff",  unit="in",width =3, height =3, res= 600,
     pointsize = 14)
P<-ggplot(data,fill=Site)+
  geom_point(aes(x=enddensity, y=biomass,fill=Site,colour=Site), 
             shape=16, size=1)+
  geom_smooth(aes(x=enddensity, y=biomass, colour=Site, fill=Site),
              method = "lm", formula = y ~ log(x))+
  xlab("EOY seedling density(/0.0625m2)")+
  ylab("Biomass (g/0.0625m2)")

P+theme_bw()+
  theme(legend.position = c(0.7, 0.75),
        legend.background = element_rect(fill='transparent'))+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank())
dev.off()
#population productivity vs end of year seedling density
tiff("productivity-EOY density.tiff",  unit="in",width =3, height =3, res= 600,
     pointsize = 14)
P<-ggplot(data,fill=Site)+
  geom_point(aes(x=enddensity, y=productivity,fill=Site,colour=Site), 
             shape=16, size=1)+
  geom_smooth(aes(x=enddensity, y=productivity, colour=Site, fill=Site),
              method = "lm", formula = y ~ log(x))+
  xlab("EOY seedling density/(0.0625m2")+
  ylab("Seeds number (/0.0625m2)")

P+theme_bw()+
  theme(legend.position = c(0.7, 0.75),
        legend.background = element_rect(fill='transparent'))+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank())
dev.off()
#_______________________________________________________________________________
#_______________________________________________________________________________
#plant trait
#population productivity vs end of year seedling density

plant_trait<-subset(plant, is.na(plant$`S.s alive seedling No./0.0625m2`)!=TRUE)
plant_trait$biomass<-plant$`Aboveground biomass_dry (g/0.0625m2)`+plant$`Belowground biomass_dry (g/0.0625m2)`
plant_trait$seed<-plant_trait$`Seed No./0.0625m2`/plant$`S.s alive seedling No./0.0625m2`
plant_trait<-plant_trait[which(is.na(plant_trait$seed)==FALSE),]
plant_trait<-plant_trait[,c(7,11:13,57,58)]

cor<-plant_trait[which(is.na(plant_trait$seed)==FALSE),]
panel.cor <- function(x, y, digits = 2, prefix = "", cex.cor, ...) {
  usr <- par("usr")
  on.exit(par(usr))
  par(usr = c(0, 1, 0, 1))
  Cor <- abs(cor(x, y)) # Remove abs function if desired
  txt <- paste0(prefix, format(c(Cor, 0.123456789), digits = digits)[1])
  if(missing(cex.cor)) {
    cex.cor <- 0.4 / strwidth(txt)
  }
  text(0.5, 0.5, txt,
       cex = 1 + cex.cor * Cor) # Resize the text by level of correlation
}
pairs(cor,
      upper.panel = panel.cor,    # Correlation panel
      lower.panel = panel.smooth, rm.na=TRUE) # Smoothed regression lines
dev.off()

tiff("plant height vs EOY density.tiff",  unit="in",width =3, height =3, res= 600,
     pointsize = 14)
P<-ggplot(plant,fill=Site)+
  geom_point(aes(x=`S.s alive seedling No./0.0625m2`*16, y=`Average height (cm)`,fill=Site,colour=Site), 
             shape=16, size=1)+
  geom_smooth(aes(x=`S.s alive seedling No./0.0625m2`*16, y=`Average height (cm)`, colour=Site, fill=Site),
              method = "lm", formula = y ~ log(x))+
  xlab("Population density per m2")+
  ylab("Plant height (cm)")

P+theme_bw()+
  theme(legend.position = c(0.7, 0.75),
        legend.background = element_rect(fill='transparent'))+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank())
dev.off()

tiff("canopy width vs EOY density.tiff",  unit="in",width =3, height =3, res= 600,
     pointsize = 14)
P<-ggplot(plant,fill=Site)+
  geom_point(aes(x=`S.s alive seedling No./0.0625m2`*16, y=`Average Plant canopy (cm)`,fill=Site,colour=Site), 
             shape=16, size=1)+
  geom_smooth(aes(x=`S.s alive seedling No./0.0625m2`*16, y=`Average Plant canopy (cm)`, colour=Site, fill=Site),
              method = "lm", formula = y ~ log(x))+
  xlab("Population density per m2")+
  ylab("Canopy with (cm)")

P+theme_bw()+
  theme(legend.position = c(0.7, 0.75),
        legend.background = element_rect(fill='transparent'))+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank())
dev.off()

tiff("tiller number vs EOY density.tiff",  unit="in",width =3, height =3, res= 600,
     pointsize = 14)
P<-ggplot(plant,fill=Site)+
  geom_point(aes(x=`S.s alive seedling No./0.0625m2`*16, y=`Average tiller number`,fill=Site,colour=Site), 
             shape=16, size=1)+
  geom_smooth(aes(x=`S.s alive seedling No./0.0625m2`*16, y=`Average tiller number`, colour=Site, fill=Site),
              method = "lm", formula = y ~ log(x))+
  xlab("Population density per m2")+
  ylab("Tiller number")

P+theme_bw()+
  theme(legend.position = c(0.7, 0.75),
        legend.background = element_rect(fill='transparent'))+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank())
dev.off()


tiff("seed producing vs EOY density.tiff",  unit="in",width =3, height =3, res= 600,
     pointsize = 14)
P<-ggplot(plant,fill=Site)+
  geom_point(aes(x=`S.s alive seedling No./0.0625m2`*16, y=`Seed No./0.0625m2`/`S.s alive seedling No./0.0625m2`,fill=Site,colour=Site), 
             shape=16, size=1)+
  geom_smooth(aes(x=`S.s alive seedling No./0.0625m2`*16, y=`Seed No./0.0625m2`/`S.s alive seedling No./0.0625m2`, colour=Site, fill=Site),
              method = "lm", formula = y ~ log(x))+
  xlab("Population density per m2")+
  ylab(" Individual seed production")

P+theme_bw()+
  theme(legend.position = c(0.7, 0.75),
        legend.background = element_rect(fill='transparent'))+
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank())
dev.off()