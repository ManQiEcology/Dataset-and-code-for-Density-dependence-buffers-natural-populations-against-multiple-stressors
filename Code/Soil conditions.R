rm(list=ls())
library(here)
library(readxl)

setwd(here::here())

#read the data
soil<-read_excel("Data/D-Ss density dependent experient.xlsx",sheet = "Soil salinity etc")
#soil strength difference
soil$Site<-factor(soil$Site,levels=unique(soil$Site))
library(Rmisc) 
#1.soil strength
soil_strength<-read_excel("D-Ss density dependent experient.xlsx",sheet = "Soil strength")
soil_strength$Site<-factor(soil_strength$Site,levels = unique(soil_strength$Site))
s_strength = summarySE(data=soil_strength, "Soil strength (N)",
                       groupvars=c("Site", "Depth"),
                       conf.interval = 0.95, na.rm = T)
#1.1 soil strength of the surface layer--ss_surface
#1.1.1Produce summary statistics of s
data<-soil_strength
library(FSA)  
ss_surface<-subset(data,Depth=="0-10 cm")
ss_sub_surface<-subset(data,Depth=="10-20 cm")
ss_ssub_surface<-subset(data, Depth=="20-40 cm")

Label<-function(ss) {
  Summarize(`Soil strength (N)` ~ Site,
            data=ss,
            digits=3)
  
  ###Fit the linear model and conduct ANOVA
  model = lm(`Soil strength (N)` ~ Site,
             data=ss)
  library(car)
  Anova(model, type="II") 
  ##### Checking assumptions of the model
  
  hist(residuals(model),col="darkgray") #A histogram of residuals from a linear model.  The distribution of these residuals should be approximately normal.
  plot(fitted(model),residuals(model))#A plot of residuals vs. predicted values.  The residuals should be unbiased and homoscedastic.  For an illustration of these properties, see this diagram by Steve Jost at DePaul University: condor.depaul.edu/sjost/it223/documents/resid-plots.gif.
  #### Tukey and Least Significant Difference mean separation tests (pairwise comparisons)
  ######Multiple comparisons to a control with Dunnett Test
  library(DescTools)
  
  DunnettTest(`Soil strength (N)` ~ Site,
              data = ss, control='High marsh')
  
  ##### comparisons
  #     Multiple comparisons in multcomp package
  library(multcomp)
  mc = glht(model,
            mcp(`Site` = "Tukey"))
  mcs = summary(mc, test=adjusted("single-step"))
  mcs
  cld(mcs,
      level=0.05,
      decreasing=TRUE)
  #     Tukey comparisons in agricolae package
  
  library(agricolae)
  HSD<-HSD.test(model, "Site" )
  HSD
  Label<-rbind(HSD$groups["High marsh",],
               HSD$groups["Mid marsh",],
               HSD$groups["Low marsh",])
}
Label_surface<-Label(ss_surface)
Label_sub_surface<-Label(ss_sub_surface)
Label_ssub_surface<-Label(ss_ssub_surface)

Label<-t(matrix(c(Label_surface$groups,Label_sub_surface$groups,Label_ssub_surface$groups),ncol = 3))

s_strength$Label<-as.vector(Label)
tiff("Results/SS density dependent-Soil strength.tiff", unit="in",width = 4, height =3, res= 600,pointsize = 14 )

library(ggplot2)
pd=position_dodge(.6)
ggplot(s_strength,
       aes(x = `Site`, y = `Soil strength (N)`,fill = Depth,color=Depth)) + 
  ylim(0,600)+
  geom_bar(stat="identity", position = "dodge", width = 0.7, show.legend = TRUE) +
  geom_errorbar(aes(ymax=`Soil strength (N)`+se, ymin=`Soil strength (N)`-se),
                width=0.2, size=0.4, color="black",position = pd)  +
  geom_text(aes(label=Label, 
                hjust=+3,vjust=-0.1*se,color=Depth))+
  labs(x = "Location",
       y = "Soil strength (N)") +
  theme_bw()  +
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.border = element_rect(colour="black")
  )

dev.off()

#2. soil bulk density
data<-soil
data$Date<-factor(data$Date,levels=unique(data$Date))
data_bulk_density<-subset(data[,c(1:3,11)],is.na(`Bulk density (g/cm3)`)!=TRUE)


s_bulk_density = summarySE(data=data_bulk_density,
                           "Bulk density (g/cm3)",
                           groupvars=c("Site","Date"),
                           conf.interval = 0.95, na.rm = T)

bd_May<-subset(data_bulk_density,Date=="2022-05-04")
bd_Jun<-subset(data_bulk_density,Date=="2022-06-26")
bd_Jul<-subset(data_bulk_density,Date=="2022-07-19")
bd_Sep<-subset(data_bulk_density,Date=="2022-09-22")
Label<-function(ss) {
  Summarize(`Bulk density (g/cm3)` ~ Site,
            data=ss,
            digits=3,na.rm = T)
  
  ###Fit the linear model and conduct ANOVA
  model = lm(`Bulk density (g/cm3)` ~ Site,
             data=ss)
  library(car)
  Anova(model, type="II") 
  ##### Checking assumptions of the model
  
  hist(residuals(model),col="darkgray") #A histogram of residuals from a linear model.  The distribution of these residuals should be approximately normal.
  plot(fitted(model),residuals(model))#A plot of residuals vs. predicted values.  The residuals should be unbiased and homoscedastic.  For an illustration of these properties, see this diagram by Steve Jost at DePaul University: condor.depaul.edu/sjost/it223/documents/resid-plots.gif.
  #### Tukey and Least Significant Difference mean separation tests (pairwise comparisons)
  ######Multiple comparisons to a control with Dunnett Test
  library(DescTools)
  
  DunnettTest(`Bulk density (g/cm3)` ~ Site,
              data = ss, control='High marsh')
  
  ##### comparisons
  #     Multiple comparisons in multcomp package
  library(multcomp)
  mc = glht(model,
            mcp(`Site` = "Tukey"))
  mcs = summary(mc, test=adjusted("single-step"))
  mcs
  cld(mcs,
      level=0.05,
      decreasing=TRUE)
  #     Tukey comparisons in agricolae package
  
  library(agricolae)
  HSD<-HSD.test(model, "Site" )
  HSD
  Label<-rbind(HSD$groups["High marsh",],
               HSD$groups["Mid marsh",],
               HSD$groups["Low marsh",])
}
Label_bd_May<-Label(bd_May)
Label_bd_Jun<-Label(bd_Jun)
Label_bd_Jul<-Label(bd_Jul)
Label_bd_Sep<-Label(bd_Sep)

Label<-t(matrix(c(Label_bd_May$groups,Label_bd_Jun$groups,Label_bd_Jul$groups,Label_bd_Sep$groups),ncol = 4))

s_bulk_density$Label<-as.vector(Label)[-9]
tiff("Results/SS density dependent-Soil bulk density.tiff", unit="in",width = 4, height =3, res= 600,pointsize = 14 )

library(ggplot2)
pd=position_dodge(.6)
ggplot(s_bulk_density,
       aes(x = `Site`, y = `Bulk density (g/cm3)`,fill = Date,color=Date)) + 
  ylim(0,2)+
  geom_bar(stat="identity", position = "dodge", width = 0.7, show.legend = TRUE) +
  geom_errorbar(aes(ymax=`Bulk density (g/cm3)`+se, ymin=`Bulk density (g/cm3)`-se),
                width=0.2, size=0.4, color="black",position = pd)  +
  geom_text(aes(label=Label, 
                hjust=+3,vjust=-80*se,color=Date))+
  labs(x = "Location",
       y = "Soil bulk density (g/cm3)") +
  theme_bw()  +
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.border = element_rect(colour="black")
  )

dev.off()

#3.soil salinity
data<-soil
data$Date<-factor(data$Date,levels=unique(data$Date))
data_s_salinity<-subset(data[,c(1:3,15)],is.na(`Soil salinity (ppt)`)!=TRUE)


s_salinity = summarySE(data=data_s_salinity,
                           "Soil salinity (ppt)",
                           groupvars=c("Site","Date"),
                           conf.interval = 0.95, na.rm = T)

ss_May<-subset(data_s_salinity,Date=="2022-05-04")
ss_Jun<-subset(data_s_salinity,Date=="2022-06-26")
ss_Jul<-subset(data_s_salinity,Date=="2022-07-19")
ss_Sep<-subset(data_s_salinity,Date=="2022-09-22")
Label<-function(ss) {
  Summarize(`Soil salinity (ppt)` ~ Site,
            data=ss,
            digits=3,na.rm = T)
  
  ###Fit the linear model and conduct ANOVA
  model = lm(`Soil salinity (ppt)` ~ Site,
             data=ss)
  library(car)
  Anova(model, type="II") 
  ##### Checking assumptions of the model
  
  hist(residuals(model),col="darkgray") #A histogram of residuals from a linear model.  The distribution of these residuals should be approximately normal.
  plot(fitted(model),residuals(model))#A plot of residuals vs. predicted values.  The residuals should be unbiased and homoscedastic.  For an illustration of these properties, see this diagram by Steve Jost at DePaul University: condor.depaul.edu/sjost/it223/documents/resid-plots.gif.
  #### Tukey and Least Significant Difference mean separation tests (pairwise comparisons)
  ######Multiple comparisons to a control with Dunnett Test
  library(DescTools)
  
  DunnettTest(`Soil salinity (ppt)` ~ Site,
              data = ss, control='High marsh')
  
  ##### comparisons
  #     Multiple comparisons in multcomp package
  library(multcomp)
  mc = glht(model,
            mcp(`Site` = "Tukey"))
  mcs = summary(mc, test=adjusted("single-step"))
  mcs
  cld(mcs,
      level=0.05,
      decreasing=TRUE)
  #     Tukey comparisons in agricolae package
  
  library(agricolae)
  HSD<-HSD.test(model, "Site" )
  HSD
  Label<-rbind(HSD$groups["High marsh",],
               HSD$groups["Mid marsh",],
               HSD$groups["Low marsh",])
}
Label_ss_May<-Label(ss_May)
Label_ss_Jun<-Label(ss_Jun)
Label_ss_Jul<-Label(ss_Jul)
Label_ss_Sep<-Label(ss_Sep)

Label<-t(matrix(c(Label_ss_May$groups,Label_ss_Jun$groups,Label_ss_Jul$groups,Label_ss_Sep$groups),ncol = 4))

s_salinity$Label<-as.vector(Label)[-9]
tiff("Results/SS density dependent-Soil salinity.tiff", unit="in",width = 4, height =3, res= 600,pointsize = 14 )

library(ggplot2)
pd=position_dodge(.6)
ggplot(s_salinity,
       aes(x = `Site`, y = `Soil salinity (ppt)`,fill = Date,color=Date)) + 
  ylim(0,15)+
  geom_bar(stat="identity", position = "dodge", width = 0.7, show.legend = TRUE) +
  geom_errorbar(aes(ymax=`Soil salinity (ppt)`+se, ymin=`Soil salinity (ppt)`-se),
                width=0.2, size=0.4, color="black",position = pd)  +
  geom_text(aes(label=Label, 
                hjust=+3,vjust=-8*se,color=Date))+
  labs(x = "Location",
       y = "Soil salinity (ppt)") +
  theme_bw()  +
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.border = element_rect(colour="black")
  )

dev.off()
#4. soil moisture
data<-soil
data$Date<-factor(data$Date,levels=unique(data$Date))
data_s_moisture<-subset(data[,c(1:3,10)],is.na(`Soil moisture/%`)!=TRUE)


s_moisture = summarySE(data=data_s_moisture,
                       "Soil moisture/%",
                       groupvars=c("Site","Date"),
                       conf.interval = 0.95, na.rm = T)

sm_May<-subset(data_s_moisture,Date=="2022-05-04")
sm_Jun<-subset(data_s_moisture,Date=="2022-06-26")
sm_Jul<-subset(data_s_moisture,Date=="2022-07-19")
sm_Sep<-subset(data_s_moisture,Date=="2022-09-22")
Label<-function(ss) {
  Summarize(`Soil moisture/%`~ Site,
            data=ss,
            digits=3,na.rm = T)
  
  ###Fit the linear model and conduct ANOVA
  model = lm(`Soil moisture/%` ~ Site,
             data=ss)
  library(car)
  Anova(model, type="II") 
  ##### Checking assumptions of the model
  
  hist(residuals(model),col="darkgray") #A histogram of residuals from a linear model.  The distribution of these residuals should be approximately normal.
  plot(fitted(model),residuals(model))#A plot of residuals vs. predicted values.  The residuals should be unbiased and homoscedastic.  For an illustration of these properties, see this diagram by Steve Jost at DePaul University: condor.depaul.edu/sjost/it223/documents/resid-plots.gif.
  #### Tukey and Least Significant Difference mean separation tests (pairwise comparisons)
  ######Multiple comparisons to a control with Dunnett Test
  library(DescTools)
  
  DunnettTest(`Soil moisture/%` ~ Site,
              data = ss, control='High marsh')
  
  ##### comparisons
  #     Multiple comparisons in multcomp package
  library(multcomp)
  mc = glht(model,
            mcp(`Site` = "Tukey"))
  mcs = summary(mc, test=adjusted("single-step"))
  mcs
  cld(mcs,
      level=0.05,
      decreasing=TRUE)
  #     Tukey comparisons in agricolae package
  
  library(agricolae)
  HSD<-HSD.test(model, "Site" )
  HSD
  Label<-rbind(HSD$groups["High marsh",],
               HSD$groups["Mid marsh",],
               HSD$groups["Low marsh",])
}
Label_sm_May<-Label(sm_May)
Label_sm_Jun<-Label(sm_Jun)
Label_sm_Jul<-Label(sm_Jul)
Label_sm_Sep<-Label(sm_Sep)

Label<-t(matrix(c(Label_sm_May$groups,Label_sm_Jun$groups,Label_sm_Jul$groups,Label_sm_Sep$groups),ncol = 4))

s_moisture$Label<-as.vector(Label)[-9]
tiff("Results/SS density dependent-Soil moisture.tiff", unit="in",width = 4, height =3, res= 600,pointsize = 14 )

library(ggplot2)
pd=position_dodge(.6)
ggplot(s_moisture,
       aes(x = `Site`, y = `Soil moisture/%`,fill = Date,color=Date)) + 
  ylim(0,30)+
  geom_bar(stat="identity", position = "dodge", width = 0.7, show.legend = TRUE) +
  geom_errorbar(aes(ymax=`Soil moisture/%`+se, ymin=`Soil moisture/%`-se),
                width=0.2, size=0.4, color="black",position = pd)  +
  geom_text(aes(label=Label, 
                hjust=+1,vjust=-8*se,color=Date))+
  labs(x = "Location",
       y = "Soil moisture (%)") +
  theme_bw()  +
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.border = element_rect(colour="black")
  )

dev.off()

