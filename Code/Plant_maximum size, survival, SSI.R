rm(list=ls())
library(here)
library(readxl)
library(dplyr)
library(ggplot2) 
library(caret)
library(lubridate)
library(lme4)
library(stringr)
library(lmerTest)
library(viridis)
library(patchwork)
library(car)
library(ARTool)
library(emmeans)
library(multcomp)
library(car)
library(ARTool)
library(multcompView)  # for compact letter display if not using emmeans::cld
library(Rmisc)

source("Code/RII.R")
source("Code/stts_display.R")

#read the dataset
setwd(here::here())
plant<-read_excel("Data/D-Ss density dependent experient.xlsx",sheet = "Plant")

#calculation of metrics
plant<-subset(plant, is.na(Site)!=TRUE)
plant$Treatment<-plant$`DnstyTrtmt(0.0625m2)`
plant$Treatment<-factor(plant$`Treatment`, levels = unique(plant$`Treatment`))
plant$Site<-factor(plant$Site,levels = unique(plant$Site))
plant$Date<-as.character(plant$Month)
plant$Month<-month(plant$Date)
plant$quadrat<-str_extract(plant$ID, "(?<=-)[0-9]+")

plant$`Mortality rate`<-100*(plant$`DnstyTrtmt(0.0625m2)`-plant$`S.s alive seedling No./0.0625m2`)/
  plant$`DnstyTrtmt(0.0625m2)`
plant$`Survival rate`<-100-plant$`Mortality rate`

plant$biomass_m2<-(plant$`Aboveground biomass_dry (g/0.0625m2)`+
                            plant$`Belowground biomass_dry (g/0.0625m2)`)/0.0625
plant$density_treat_m2<-plant$`DnstyTrtmt(0.0625m2)`/0.0625
plant$seed_production_m2<-plant$`Seed No./0.0625m2`/0.0625
plant$`biomass per ind_obsv` <- plant$biomass_m2/plant$density_treat_m2
plant$seed_production_ind<-plant$seed_production_m2/plant$density_treat_m2
plant$ID<-factor(plant$ID,levels = unique(plant$ID))
plant$herbivory<- as.numeric(plant$`Grazing caused S.s dead No./0.0625m2`)

plant_sep <- plant[plant$Month == 9, ]

#calculate intraspecific competition index,RII
HM<-subset(plant_sep, Site=="High marsh")
MM<-subset(plant_sep, Site=="Mid marsh")
LM<-subset(plant_sep, Site=="Low marsh")

##find the maximum biomass individual can achieve when growing solo
biomass_solo_HM<-mean(HM$`biomass per ind_obsv` [which(HM$`DnstyTrtmt(0.0625m2)`==2)],
                      na.rm=T)
biomass_solo_MM<-mean(MM$`biomass per ind_obsv`[which(MM$`DnstyTrtmt(0.0625m2)`==2)],
                      na.rm=T)
biomass_solo_LM<-mean(LM$`biomass per ind_obsv`[which(LM$`DnstyTrtmt(0.0625m2)`==2)],
                      na.rm=T)
RII_HM<-RII(HM$`biomass per ind_obsv`,biomass_solo_HM)
RII_MM<-RII(MM$`biomass per ind_obsv`,biomass_solo_MM) 
RII_LM<-RII(LM$`biomass per ind_obsv`,biomass_solo_LM) 
length_plant<-dim(plant)[1]
plant$RII[(length_plant-44):length_plant]<-c(RII_HM,RII_MM,RII_LM)
plant_sep <- plant[plant$Month == 9, ]
#--------------------------------------------
#data screening
# Group and sum
accumulated_herbivory_disturbance <- aggregate(
  herbivory ~ ID+`DnstyTrtmt(0.0625m2)`,
  data = plant,
  FUN = function(x) sum(x, na.rm = TRUE)
)
accumulated_herbivory_disturbance$herbivry_mortality<-
  accumulated_herbivory_disturbance$herbivory/accumulated_herbivory_disturbance$`DnstyTrtmt(0.0625m2)`

removed_ID<- accumulated_herbivory_disturbance$ID[which(accumulated_herbivory_disturbance$herbivry_mortality>0.6)]
plant_filtered <- plant %>%
  filter(!ID %in% removed_ID)



plant_filtered_sep<-plant_filtered %>% 
  filter(Month == 9)

#-----------------------------------------------

plant<-as.data.frame(plant)
#get the statistical test for below response varaible
response_vars_monthly_test <- c("Average height (cm)", 
                                "Average plant canopy (cm)", 
                                "Average tiller number",
                                "Survival rate")
response_vars_sep_test <-c(response_vars_monthly_test,
                           "biomass per ind_obsv",
                           "seed_production_ind",
                           "seed_production_m2",
                           "biomass_m2", 
                           "RII")

response_vars_sep_plot <-response_vars_sep_test

ylab<-c("Height (cm)", 
        "Width (cm)", 
        "Tiller number", 
        "Survival rate (%)",
        "Individual biomass (g)",
        "Individual reproduction",
        "Seed production (per m²)", 
        "Population biomass (per m²)",
        "Relative Interaction Index (RII)")
names(ylab)<-response_vars_sep_plot

for (var in response_vars_monthly_test) {
  print(var)
  model<-lm(formula=as.formula(paste0("`", var, "` ~ 
                                        Site * `DnstyTrtmt(0.0625m2)` * Month")),
                                        data = plant)
  print(summary(model))
  print(Anova(model, type = "III"))
  
}


letter_dict <- list()
for (var in response_vars_sep_test) {
  cat("\n------------------------\n")
  cat("Variable:", var, "\n")
  
  model_data <- plant_sep %>%
    dplyr::select(all_of(var), Site, Treatment) %>%
    tidyr::drop_na()
  model_data$Treatment <- factor(model_data$Treatment)
  model_data$Site <- factor(model_data$Site)
  
  formula_raw <- as.formula(paste0("`", var, "` ~ Site * Treatment"))
  model_raw <- lm(formula_raw, data = model_data)
  
  shapiro_raw <- shapiro.test(resid(model_raw))
  cat("Shapiro-Wilk p-value (raw):", shapiro_raw$p.value, "\n")
  
  use_log <- FALSE
  use_art <- FALSE
  
  if (shapiro_raw$p.value < 0.05) {
    temp_var_name <- paste0("log_", var)
    model_data[[temp_var_name]] <- log(model_data[[var]] + 1)
    formula_log <- as.formula(paste0("`", temp_var_name, "` ~ Site * Treatment"))
    model_log <- lm(formula_log, data = model_data)
    shapiro_log <- shapiro.test(resid(model_log))
    cat("Shapiro-Wilk p-value (log-transformed):", shapiro_log$p.value, "\n")
    
    if (shapiro_log$p.value >= 0.05) {
      model <- model_log
      use_log <- TRUE
      cat("=> Using log-transformed model\n")
    } else {
      cat("=> Still not normal. Using ARTool.\n")
      use_art <- TRUE
    }
  } else {
    model <- model_raw
    cat("=> Using raw model\n")
  }
  
  letter_dict[[var]] <- list()
  
  if (use_art) {
    art_model <- art(formula_raw, data = model_data)
    anova_result <- anova(art_model)
    print(anova_result)
    interaction_p <- anova_result[["Pr(>F)"]][which(rownames(anova_result) == "Site:Treatment")]
    
    if (!is.na(interaction_p) && interaction_p < 0.05) {
      emms <- emmeans(artlm(art_model, term = "Site:Treatment"), ~ Site * Treatment)
      cld_res <- cld(emms, Letters = letters, adjust = "tukey")
      letter_dict[[var]][["Site:Treatment"]] <- cld_res
    } else {
      site_em <- emmeans(artlm(art_model, "Site"), ~ Site)
      trt_em  <- emmeans(artlm(art_model, "Treatment"), ~ Treatment)
      letter_dict[[var]][["Site"]] <- cld(site_em, Letters = letters, adjust = "tukey")
      letter_dict[[var]][["Treatment"]] <- cld(trt_em, Letters = letters, adjust = "tukey")
    }
  } else {
    aov_res <- Anova(model, type = "II")
    print(aov_res)
    interaction_p <- aov_res[["Pr(>F)"]][which(rownames(aov_res) == "Site:Treatment")]
    
    if (!is.na(interaction_p) && interaction_p < 0.05) {
      emms <- emmeans(model, ~ Site * Treatment)
      cld_res <- cld(emms, Letters = letters, adjust = "tukey")
      letter_dict[[var]][["Site:Treatment"]] <- cld_res
    } else {
      site_em <- emmeans(model, ~ Site)
      trt_em <- emmeans(model, ~ Treatment)
      letter_dict[[var]][["Site"]] <- cld(site_em, Letters = letters, adjust = "tukey")
      letter_dict[[var]][["Treatment"]] <- cld(trt_em, Letters = letters, adjust = "tukey")
    }
  }
}

##########3
library(dplyr)
library(tidyr)
library(car)
library(ARTool)
library(emmeans)

letter_dict <- list()

# helper: trim spaces in cld letters and keep a clean data frame
clean_cld <- function(x) {
  x <- as.data.frame(x)
  if (".group" %in% names(x)) {
    x$.group <- trimws(x$.group)
  }
  x
}

for (var in response_vars_sep_test) {
  cat("\n------------------------\n")
  cat("Variable:", var, "\n")
  
  model_data <- plant_sep %>%
    dplyr::select(all_of(var), Site, Treatment) %>%
    tidyr::drop_na()
  
  model_data$Treatment <- factor(model_data$Treatment)
  model_data$Site <- factor(model_data$Site)
  
  formula_raw <- as.formula(paste0("`", var, "` ~ Site * Treatment"))
  model_raw <- lm(formula_raw, data = model_data)
  
  shapiro_raw <- shapiro.test(resid(model_raw))
  cat("Shapiro-Wilk p-value (raw):", shapiro_raw$p.value, "\n")
  
  use_log <- FALSE
  use_art <- FALSE
  model <- model_raw
  
  if (shapiro_raw$p.value < 0.05) {
    temp_var_name <- paste0("log_", var)
    model_data[[temp_var_name]] <- log(model_data[[var]] + 1)
    formula_log <- as.formula(paste0("`", temp_var_name, "` ~ Site * Treatment"))
    model_log <- lm(formula_log, data = model_data)
    
    shapiro_log <- shapiro.test(resid(model_log))
    cat("Shapiro-Wilk p-value (log-transformed):", shapiro_log$p.value, "\n")
    
    if (shapiro_log$p.value >= 0.05) {
      model <- model_log
      use_log <- TRUE
      cat("=> Using log-transformed model\n")
    } else {
      cat("=> Still not normal. Using ARTool.\n")
      use_art <- TRUE
    }
  } else {
    cat("=> Using raw model\n")
  }
  
  letter_dict[[var]] <- list()
  
  if (use_art) {
    art_model <- art(formula_raw, data = model_data)
    anova_result <- anova(art_model)
    print(anova_result)
    
    interaction_p <- anova_result[["Pr(>F)"]][which(rownames(anova_result) == "Site:Treatment")]
    
    if (!is.na(interaction_p) && interaction_p < 0.05) {
      cat("=> Strong interaction: comparing Treatment within each Site\n")
      
      # simple effects: Treatment within Site
      emms <- emmeans(artlm(art_model, "Site:Treatment"), ~ Treatment | Site)
      cld_res <- cld(emms, Letters = letters, adjust = "tukey")
      
      letter_dict[[var]][["Site:Treatment"]] <- clean_cld(cld_res)
      
    } else {
      cat("=> No strong interaction: comparing main effects\n")
      
      site_em <- emmeans(artlm(art_model, "Site"), ~ Site)
      trt_em  <- emmeans(artlm(art_model, "Treatment"), ~ Treatment)
      
      letter_dict[[var]][["Site"]] <- clean_cld(cld(site_em, Letters = letters, adjust = "tukey"))
      letter_dict[[var]][["Treatment"]] <- clean_cld(cld(trt_em, Letters = letters, adjust = "tukey"))
    }
    
  } else {
    aov_res <- Anova(model, type = "II")
    print(aov_res)
    
    interaction_p <- aov_res[["Pr(>F)"]][which(rownames(aov_res) == "Site:Treatment")]
    
    if (!is.na(interaction_p) && interaction_p < 0.05) {
      cat("=> Strong interaction: comparing Treatment within each Site\n")
      
      # simple effects: Treatment within Site
      emms <- emmeans(model, ~ Treatment | Site)
      cld_res <- cld(emms, Letters = letters, adjust = "tukey")
      
      letter_dict[[var]][["Site:Treatment"]] <- clean_cld(cld_res)
      
    } else {
      cat("=> No strong interaction: comparing main effects\n")
      
      site_em <- emmeans(model, ~ Site)
      trt_em  <- emmeans(model, ~ Treatment)
      
      letter_dict[[var]][["Site"]] <- clean_cld(cld(site_em, Letters = letters, adjust = "tukey"))
      letter_dict[[var]][["Treatment"]] <- clean_cld(cld(trt_em, Letters = letters, adjust = "tukey"))
    }
  }
}
############


plant_sep$Site<-factor(plant_sep$Site, levels=c("High marsh", "Low marsh", "Mid marsh"))

#get the plot for below varaible
p<-list()
for (var in response_vars_sep_plot) {
  summary_df <- summarySE(
    data = plant_sep,
    measurevar = var,
    groupvars = c("density_treat_m2", "Site"),
    na.rm = TRUE
  )
  
  colnames(summary_df)<-c("density_treat_m2", "Site","N", "mean", "sd","se" ,"ci")
  if (var == "biomass per ind_obsv"|var == "Average plant canopy (cm)") {
    legend_option <- c(0.6, 0.8)
  } else {
    legend_option <- "none"
  }
  
  p[[var]] <- ggplot(summary_df, aes(x = density_treat_m2, y = mean, color = Site)) +
    geom_line(aes(group = Site), size = 1) +
    geom_point(size = 2) +
    geom_errorbar(aes(ymin = mean - se, ymax = mean + se), width = 0.3) +
    scale_color_manual(
      values = c("High marsh"="#909FC8", "Low marsh"="#6ABFA5", "Mid marsh"="#F79067"),
      labels = c("High marsh"="Benign condition (HM)",
                 "Mid marsh"="Most stressful condition (MM)", 
                 "Low marsh"="Stressful condition (LM)")
    )+
    #scale_color_viridis(discrete = TRUE, option = "D") +
    labs(x = "Initial seedling density (per m²)", y = ylab[var]) +
    theme_minimal(base_size = 12)+
    theme(legend.position = legend_option,
          panel.grid.minor = element_blank(),
          panel.grid.major = element_blank(),# removes subgrid lines
          axis.line = element_line(color = "black"),  # adds x and y axis lines
          axis.ticks = element_line(color="black"),
          panel.border = element_blank()  # removes border around plot panel (optional)
          
          )
}





# Add a spacer to the end of the top row
plotS1 <- p$`Average height (cm)` | 
  p$`Average plant canopy (cm)`|  p$`Average tiller number` +
  plot_annotation(tag_levels = "a") 


plot2_top<-p$`biomass per ind_obsv`|p$seed_production_ind| p$`Survival rate`
plot2_bottom <- p$biomass_m2|p$seed_production_m2|p$RII



plot2 <- plot2_top / plot2_bottom +
  plot_annotation(tag_levels = "a")  # Tags subplots with a, b, c, ...

plotS1
plot2
ggsave("Results/Fig.S1.png", plot = plotS1,
       width = 8.5, height = 3, dpi = 600 )


ggsave("Results/Fig2.png", plot = plot2,
       width = 8.5, height = 5, dpi = 600 )


#Individual biomass responding to initial density

#-------------------------
#Nested ANOVA test for individual size across seedling density levels and sites
plant_sep$density_treat_m2<-factor(plant_sep$density_treat_m2)
anova_model_indiviudal_biomass <- aov(`biomass per ind_obsv` ~ Site + Site:density_treat_m2,
                                      data=plant_sep)
stts_display(anova_model_indiviudal_biomass) # replace the variable in the bracket if required
Letters_individual_biomass<-data.frame(
  "Ind_HM"=c("a",	"ab",	"b",	"b",	"b"),
  "Ind_MM"= c("",	"",	"",	"",	""),
  "Ind_LM"= c("",	"",	"",	"",	""))

#--------------------------
#PLOTTING THE RESULT

ind_biomass<-summarySE(data=plant_sep,
                       measurevar = "biomass per ind_obsv",
                       groupvars = c("Site","density_treat_m2"), 
                       conf.interval = 0.95, 
                       na.rm = T )

# Combine letters the plot data
ind_biomass$Letter <- c(Letters_individual_biomass$Ind_HM, 
                        Letters_individual_biomass$Ind_MM, 
                        Letters_individual_biomass$Ind_LM)

plot_ind_biomass<-
  ggplot(ind_biomass, aes(x = density_treat_m2, 
                          y = `biomass per ind_obsv`, 
                          fill = Site)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.9), width = 0.7) +
  geom_errorbar(aes(ymin = `biomass per ind_obsv` - se, ymax = `biomass per ind_obsv` + se),
                width = 0.2,
                position = position_dodge(width = 0.9),
                color = "black") +
  geom_text(aes(label = Letter,
                y = `biomass per ind_obsv` + se,
                color=Site), 
            position = position_dodge(width = 0.9), 
            vjust = -0.5, size = 3,show.legend = FALSE) +
  ylim(0, 20) +
  xlab("") +
  ylab("EOY individual biomass (g)") +
  theme_bw() +
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.border = element_rect(colour = "black"),
        legend.position = c(256, 0.5),
        legend.background = element_rect(fill = 'transparent'))



#--------------------------------------------------------------------------------
#-----------------------------------------

#------------------------
#PLOTTING THE RESULT
RII_sum<-summarySE(data=RII,"RII",
                   groupvars=c("Site","density_treat_m2"),
                   conf.interval = 0.95, na.rm = T ) 

# Combine letters the plot data
RII_sum$Letter <- c(Letters_RII$RII_HM, 
                    Letters_RII$RII_MM, 
                    Letters_RII$RII_LM)

plot_RII<-
  ggplot(RII_sum, aes(x = density_treat_m2, 
                      y = RII, 
                      fill = Site)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.9), width = 0.7) +
  geom_errorbar(aes(ymin = RII - se, ymax = RII + se),
                width = 0.2,
                position = position_dodge(width = 0.9),
                color = "black") +
  geom_text(aes(label = Letter,
                y = RII - se,
                color=Site), 
            position = position_dodge(width = 0.9), 
            vjust = 1.3, hjust=0.5,  
            size = 3,show.legend = FALSE) +
  ylim(-1, 0.5) +
  xlab(expression(paste("Initial seedling density (ind/", m^2,")"))) +
  ylab(" Relative Interaction Index") +
  theme_bw() +
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.border = element_rect(colour = "black"),
        legend.position = c(256, 0.2),
        legend.background = element_rect(fill = 'transparent'))

final_plot_1 <- (plot_ind_biomass / plot_RII)+
  plot_annotation(tag_levels = 'a')     # panel tags a, b, c
right_col<-plot_ind_biomass / plot_RII
left_col<-LogBvsLogN 

final_plot_2 <- left_col|right_col+
  plot_annotation(tag_levels = 'a')     # panel tags a, b, c


ggsave ("Results/ind_bio & RII.tiff", 
        final_plot_1, width = 5, height = 5, dpi = 600, compression = "lzw")

ggsave ("Results/all_in_one.tiff", 
        final_plot_2, width = 8, height = 5, dpi = 600, compression = "lzw")


