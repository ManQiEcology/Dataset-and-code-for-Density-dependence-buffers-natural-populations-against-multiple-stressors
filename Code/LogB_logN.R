rm(list=ls())
library(here)
library(readxl)
library(dplyr)
library(ggplot2) 
library(caret)
library(ggtext)
library(lubridate)
library(stringr)
library(viridis)

setwd(here::here())
plant<-read_excel("Data/D-Ss density dependent experient.xlsx",sheet = "Plant")
plant<-subset(plant, is.na(plant$Site)!=TRUE)

plant$Treatment<-plant$`DnstyTrtmt(0.0625m2)`
plant$Treatment<-factor(plant$`Treatment`, levels = unique(plant$`Treatment`))
plant$Site<-factor(plant$Site,levels = unique(plant$Site))
plant$Date<-as.character(plant$Month)
plant$Month<-month(plant$Date)
plant$quadrat<-str_extract(plant$ID, "(?<=-)[0-9]+")
plant$biomass_m2<-(plant$`Aboveground biomass_dry (g/0.0625m2)`+
                     plant$`Belowground biomass_dry (g/0.0625m2)`)/0.0625
plant$density_treat_m2<-plant$`DnstyTrtmt(0.0625m2)`/0.0625
plant$seed_production_m2<-plant$`Seed No./0.0625m2`/0.0625
plant$`biomass per ind_obsv` <- plant$biomass_m2/plant$density_treat_m2
plant$seed_production_ind<-plant$seed_production_m2/plant$density_treat_m2
plant$ID<-factor(plant$ID,levels = unique(plant$ID))
plant$herbivory<- as.numeric(plant$`Grazing caused S.s dead No./0.0625m2`)

plant<-as.data.frame(plant)

################################################################################
#5.2 plot the density-biomass curve
library(Rmisc)



plant_SEP<-subset(plant, plant$Month==9)

biomass<-summarySE(data=plant_SEP,"biomass per ind_obsv",
                   groupvars=c("Site","Treatment", "Month"),
                   conf.interval = 0.95, na.rm = T) 

dsty<-summarySE(data=plant_SEP,"S.s alive seedling No./0.0625m2",
                groupvars=c("Site","Treatment", "Month"),
                conf.interval = 0.95, na.rm = T ) 


BN<-data.frame(Site=biomass$Site,
               Treatment=biomass$Treatment,
               Month=biomass$Month,
               M_biomass=biomass$`biomass per ind_obs`,
               M_biomass_se=biomass$se,
               Density=dsty$`S.s alive seedling No./0.0625m2`,
               Density_se=dsty$se)

BN_hm<-subset(BN, BN$Site=="High marsh")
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

################################################################################

plant_SEP<-subset(plant, plant$Month==9 & plant$`S.s alive seedling No./0.0625m2`!=0)
plant_SEP$log_density_treat_m2<-log10(as.numeric(plant_SEP$density_treat_m2))
plant_SEP$`S.s alive seedling No./m2`<-plant_SEP$`S.s alive seedling No./0.0625m2`*1/0.0625

#filtering out highly disturbed sites
plant_SEP<-subset(plant_SEP, 
                    #plant_SEP$ID!="LM16-1"&
                    plant_SEP$ID!="LM16-2"&
                    plant_SEP$ID!="LM16-3"&
                    plant_SEP$ID!="LM32-2"&
                    plant_SEP$ID!="LM32-3"&
                    plant_SEP$ID!="MM16-3"&
                    plant_SEP$ID!="MM32-1"&
                    plant_SEP$ID!="HM16-2")

plant_SEP_sub<-subset(plant_SEP, plant_SEP$Site=="High marsh")


#statistical test of logB-logN relationship
alpha<-NULL
R_square<-NULL
CI<-NULL
se<-NULL
t_value<-NULL
p_valie<-NULL

for (site in c("High marsh", "Mid marsh", "Low marsh")) {
    model_singular<-lm(log10(`biomass per ind_obsv`)~   #get the linear regression of each marsh site
                         log10(`S.s alive seedling No./m2`), 
                       data = subset(plant_SEP,
                                     Site==site))
    
    coef_est <- coef(model_singular)["log10(`S.s alive seedling No./m2`)"]
    se_est <- summary(model_singular)$coefficients["log10(`S.s alive seedling No./m2`)", "Std. Error"]
    df <- df.residual(model_singular)
    
    t_value_temp <- (coef_est - (-1)) / se_est
    p_value_temp <- 2 * pt(-abs(t_value_temp), df)
    
    CI_temp <- coef(model_singular)
    alpha_temp<-model_singular$coefficients[2]
    R_square_temp <- summary(model_singular)$r.squared 
    
    
    alpha[site] <-alpha_temp
    R_square[site]<-R_square_temp
    CI[site] <-CI_temp
    se[site]<-se_est
    t_value[site]<-t_value_temp
    p_value[site]<-p_value_temp
    
}

model_interaction <- lm(log10(`biomass per ind_obsv`) ~ 
                          log10(`S.s alive seedling No./m2`) * Site, #test the slope difference between drought and TFE at canopy level and subcanopy level
                        data = plant_SEP)
print(summary(model_interaction))



#-------------------------------------------------------------------------------
#plot the self-thinning curve of S. salsa at different zone of marsh
#define the text printed in the figure
inter_1 <- c(2.2,1.5)
inter_2 <- c(2.2,0.9)
inter_3 <- c(2.2,1.2)
text_1 <- bquote(
  alpha == .(round(unname(alpha["High marsh"]), 2)) * 
    ", " * r^2 * " = " * .(round(unname(R_square["High marsh"]), 2))
)


text_2 <- bquote(
  alpha == .(round(unname(alpha["Mid marsh"]), 2)) * 
    ", " * r^2 * " = " * .(format(round(unname(R_square["Mid marsh"]), 2), nsmall = 2))
)

text_3 <- bquote(
  alpha == .(round(unname(alpha["Low marsh"]), 2)) * 
    ", " * r^2 * " = " * .(format(round(unname(R_square["Low marsh"]), 2), nsmall = 2))
)

plant_SEP$Site<-factor(plant_SEP$Site, levels = c("High marsh", "Low marsh", "Mid marsh"))

LogBvsLogN<-
  ggplot(plant_SEP) +
  geom_point(aes(x = log10(`S.s alive seedling No./m2`), 
                 y = log10(`biomass per ind_obsv`), 
                 color = Site,
                 size = `seed_production_m2`), 
             shape = 16, alpha = 1) +
  scale_color_manual(
    values = c("High marsh"="#909FC8", "Low marsh"="#6ABFA5", "Mid marsh"="#F79067"),
    labels = c("High marsh"="Benign condition (HM)",
               "Mid marsh"="Most stressful condition (MM)", 
               "Low marsh"="Stressful condition (LM)")
  )+
  geom_smooth(aes(x = log10(`S.s alive seedling No./m2`), 
                  y = log10(`biomass per ind_obsv`), 
                  color = Site), 
              method = "lm", formula = y ~ poly(x, 1), se = TRUE, alpha=0.2) +
  annotate("text", x = inter_1[1], y = inter_1[2], label = deparse(text_1), parse = TRUE, color="#909FC8") +
  annotate("text", x = inter_3[1], y = inter_3[2], label = deparse(text_3), parse = TRUE, color="#6ABFA5") +
  annotate("text", x = inter_2[1], y = inter_2[2], label = deparse(text_2), parse = TRUE, color="#F79067") +
  #scale_color_viridis(discrete = TRUE, option = "D") +  # viridis color for both
  xlab(expression(paste("EOY plant density (per ", m^2, " ,log10 scale",")",))) +
  ylab(expression(paste("EOY individual biomass (g, log10 scale)"))) +
  xlim(1,3)+
  #ylim(-1,3)+
  coord_fixed(ratio = 1) +
  theme_minimal() +
  scale_size_continuous(name = ("Seed production (per m²)")) +
  theme(
    legend.position = "right")
LogBvsLogN 



teal_full <- c(
  "#e6f4f2", "#d1ebe7", "#b7dcd7", "#9cc7c4", "#7bb3ad",
  "#5e9f98", "#4d8f8f", "#3a7c74", "#2f6f63", "#265a52", "#1d4b43"
)



#------
ggsave ("Results/EOY log B vs EOY log N.tiff.tiff", 
        LogBvsLogN, width = 6, height = 4, dpi = 600, compression = "lzw")




################################################################################

################################################################################
