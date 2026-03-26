library(readxl)
library(tidyverse)
library(extrafont)
library(lme4)
library(lmerTest)
library(betaDelta)
library(lm.beta)
library(ggeffects)
library(marginaleffects)
library(ggtext)
#load packages

fp <- read_excel("ABC_12mo_FP_PCIRS_coding_20250206_forDylan.xlsx")
fpOld <- read_excel("ABC_CARE_12mo_FP_PCIRS_for_DDB.xlsx")
#read data

(fp_clean <- fp %>%
    mutate(ID = as.character(ID),
           Episode = as.integer(`Episode (2-min each)`),
           CG = factor(`CG1 or CG2?`, levels = c("CG1", "CG2"))) %>%
    rename(Intrusiveness = Intrusiveness_con,
           Sensitivity = Sensitivity_con,
           Attention = `Joint Attention_con`,
           Persistence = Persistence_con) %>% 
    arrange(ID, CG, Episode))
#clean up the data names for ease of access

fp_clean %>% 
  distinct(ID,CG)
#116 total dyads
#85 unique kids (31 of whom have a FP with each parent)


########## Creating a primary DF with session averages, lagged variables, residuals, etc.

(fp_averages <- fp_clean %>%
    group_by(ID, CG) %>%
    arrange(Episode) %>%
    mutate(Persistence_next = lead(Persistence),
           Attention_next = lead(Attention),
           mean_intrusiveness = mean(Intrusiveness, na.rm = TRUE),
           mean_persistence = mean(Persistence, na.rm = TRUE),
           mean_attention = mean(Attention, na.rm = TRUE),
           mean_sensitivity = mean(Sensitivity, na.rm = TRUE),
           residualIntrusive = Intrusiveness - mean_intrusiveness,
           residualPersistence = Persistence - mean_persistence,
           residualAttention = Attention - mean_attention,
           residualSensitivity = Sensitivity - mean_sensitivity,
           CGid = paste0(ID,"_",CG)) %>% 
    select(ID,CG,Episode,Intrusiveness,Persistence,Attention, Sensitivity,CGid,
           Persistence_next,Attention_next,
           mean_intrusiveness,mean_persistence, mean_attention, mean_sensitivity,
           residualIntrusive, residualPersistence, residualAttention, residualSensitivity))
#clean up the data names for ease of access

fp_averages %>% 
  distinct(CGid)
#double checking distinct caregiver/child ID pairs in this dataet

#fp_averagesZ <- fp_averages %>% 
# mutate(PersistenceZ = scale(Persistence),
#         SensitivityZ = scale(Sensitivity),
#         residualSensitivityZ = scale(residualSensitivity),
#         Persistence_nextZ = scale(Persistence_next))
#making scaled versions of our variables of interest so betas are standardized


##### Modeling general relationships across the session

acrossSessionModel <- lmer(Persistence ~ Sensitivity + (1|CGid), data = fp_averages)
#modeling relationship between average caregiving sensitivity and child persistence across the session

summary(acrossSessionModel)
#looks like we have a significant relationship between sensitivity and attention

predAcross <- predictions(acrossSessionModel, 
                    newdata = datagrid(Sensitivity = seq(min(fp_averages$Sensitivity, na.rm = TRUE), 
                                                         max(fp_averages$Sensitivity, na.rm = TRUE), 
                                                         length.out = 100)))
#making a set of model predictions, note that these are pointwise CI's for now 

ggplot(mtcars, aes(x = mpg, y = wt)) +
  geom_point() +
  labs(title = "**A** test title") +
  theme(plot.title = element_markdown())



(fig1 <- predAcross %>% 
    ggplot(aes(x = Sensitivity, y = estimate)) +
    geom_jitter(data = fp_averages, aes(x = Sensitivity, y = Persistence),
                alpha = 0.6, color = "darkgreen",
                position = position_jitter(width = 0.175, height = 0.175)) +
    geom_line(color = "darkgreen", linewidth = 2) +
    geom_ribbon(aes(x = Sensitivity, ymin = conf.low, ymax = conf.high),
                alpha = 0.5, fill = "seagreen", color = "darkgreen")+
    scale_x_continuous(breaks = seq(1, 7, by = 1)) + 
    scale_y_continuous(breaks = seq(1, 7, by = 1)) + 
  labs(x = "Caregiver Sensitivity Score", 
       y = "Child Sustained Attention Score",
       title = "Between-Dyad Caregiver Sensitivity and \nChild Sustained Attention")+
  theme_minimal() +
  theme(text = element_text(family = "Avenir", size = 30),
        axis.title = element_text(size = 26),
        plot.margin = margin(t=12,l=12,r=12,b=12,unit="pt"),
        plot.background = element_rect(color = "#caad68",
                                       fill = "white",
                                       linewidth = 4)))
  
ggsave("fig1sanSerif.png",fig1,width = 13,height = 11, units = "in",
       dpi = 300)



##### Modeling how caregiving sensitive in one epoch as compared to their average across session, relates to avg chil attn

residualSensitivityModel <- lmer(Persistence ~ residualSensitivity + (1|CGid), data = fp_averages)
#modeling how a caregivers diff from session baseline predicts average attention of child in that 

summary(residualSensitivityModel)
#also seeing some significant effects here

predResidual <- predictions(residualSensitivityModel, 
                            newdata = datagrid(residualSensitivity = seq(min(fp_averages$residualSensitivity, na.rm = TRUE), 
                                                                 max(fp_averages$residualSensitivity, na.rm = TRUE), 
                                                                 length.out = 100)))
#prediction matrix

(fig2 <- predResidual %>% 
    ggplot(aes(x = residualSensitivity, y = estimate))+ 
    geom_jitter(data = fp_averages, aes(x = residualSensitivity, y = Persistence),
                alpha = 0.6, color = "steelblue",
                position = position_jitter(width = 0.175, height = 0.175)) +
    geom_line(color = "steelblue") +
    geom_ribbon(aes(x = residualSensitivity, ymin = conf.low, ymax = conf.high),
                alpha = 0.5, fill = "lightsteelblue", color = "steelblue")+
    scale_x_continuous(breaks = seq(-2, 2, by = 1)) + 
    scale_y_continuous(breaks = seq(1, 7, by = 1)) + 
    labs(x = "Caregiver Relative Sensitivity Score\n(Difference from Session Average)", 
         y = "Child Sustained Attention Score",
         title = "Within-Dyad Caregiver Sensitivity and \nChild Sustained Attention") +
    theme_minimal() +
    theme(text = element_text(family = "Avenir", size = 30),
          axis.title = element_text(size = 26),
          plot.margin = margin(t=12,l=12,r=12,b=12,unit="pt"),
          plot.background = element_rect(color = "#caad68",
                                         fill = "white",
                                         linewidth = 4)))
# plotting figure 2 

ggsave("fig2sansSerif.png",fig2,width = 13,height = 12, units = "in",
       dpi = 300)
#saving as a png


##### Modeling how caregiving sensitivity relates to average child attention

nextEpochBySensitivityModel <- lmer(Persistence_next ~ Sensitivity + (1|CGid), data = fp_averages)
#modeling how child attention in the next 2-minute epoch is predicted by caregiver sensitivity in prior

summary(nextEpochBySensitivityModel)
#also seeing some significant effects here

predNextEpoch <- predictions(nextEpochBySensitivityModel, 
                            newdata = datagrid(Sensitivity = seq(min(fp_averages$Sensitivity, na.rm = TRUE), 
                                                                         max(fp_averages$Sensitivity, na.rm = TRUE), 
                                                                         length.out = 100)))
#prediction matrices 

(fig3 <- predNextEpoch %>% 
    ggplot(aes(x = Sensitivity, y = estimate))+ 
    geom_jitter(data = fp_averages, aes(x = Sensitivity, y = Persistence_next),
                alpha = 0.6, color = "orchid4",
                position = position_jitter(width = 0.175, height = 0.175)) +
    geom_line(color = "orchid4", linewidth =2) +
    geom_ribbon(aes(x = Sensitivity, ymin = conf.low, ymax = conf.high),
                alpha = 0.5, fill = "orchid3", color = "orchid4")+
    scale_x_continuous(breaks = seq(1, 7, by = 1)) + 
    scale_y_continuous(breaks = seq(1, 7, by = 1)) + 
    labs(x = "Caregiver Sensitivity Score", 
         y = "Child Sustained Attention Score (Next Epoch)",
         title = "Within-Dyad Caregiver Sensitivity and \nLagged Child Sustained Attention") +
    theme_minimal() +
    theme(text = element_text(family = "Avenir", size = 30),
          axis.title = element_text(size = 26),
          plot.margin = margin(t=12,l=12,r=12,b=12,unit="pt"),
          plot.background = element_rect(color = "#caad68",
                                         fill = "white",
                                         linewidth = 4)))
#creating figure three


ggsave("fig3sansSerif.png",fig3,width = 13,height = 11, units = "in",
       dpi = 300)
#saving as as png




