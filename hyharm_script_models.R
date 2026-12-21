library(readxl)
library(lme4)
library(nlme)
library(sjPlot)
library(emmeans)
library(ggplot2) 
library(ggprism)
library(ggpubr)
library(effects)
library(patchwork)
library(robustlmm)
library(ggpattern)
#________________________Import data________________________________________________________________________________________________________________________

hyharm <- read_excel("Your path/APIM_data_real.xlsx")
View(hyharm)
summary(hyharm)

hyharm <- read_excel("Your path/APIM_data_sim.xlsx")
View(hyharm)
summary(hyharm)
#________________________Recode variables________________________________________________________________________________________________________________________
hyharm[hyharm == "T"] <- NA
hyharm$Pair_id <- factor(hyharm$Pair_id)
hyharm$Trial <- as.numeric(hyharm$Time) 
hyharm$Trial.z <- (hyharm$Trial - mean(hyharm$Trial))/sd(hyharm$Trial)
hyharm$Run <- factor(hyharm$Run)
hyharm$Actor_outcome <- factor(hyharm$Actor_outcome, levels = c(1, 2), labels = c("Self-harm", "Aggression"))
hyharm$Actor_predictor <- factor(hyharm$Actor_predictor, levels = c(1, 2), labels = c("Self-harm", "Aggression"))
hyharm$Partner_predictor <- factor(hyharm$Partner_predictor, levels = c(1, 2), labels = c("No-provocation", "Provocation"))
hyharm$Reward <- factor(hyharm$Reward, levels = c(1, 2, 3), labels = c("Self>Other", "Equal", "Other>Self"))
hyharm$BPAQ <- as.numeric(hyharm$BPAQ)
hyharm$BPAQ.z <- (hyharm$BPAQ - mean(hyharm$BPAQ))/sd(hyharm$BPAQ)
hyharm$SQ <- as.numeric(hyharm$SQ)
hyharm$SQ.z <- (hyharm$SQ - mean(hyharm$SQ, na.rm=TRUE))/sd(hyharm$SQ, na.rm=TRUE)  
hyharm$SP <- as.numeric(hyharm$SP)
hyharm$SP.z <- (hyharm$SP - mean(hyharm$SP, na.rm=TRUE))/sd(hyharm$SP, na.rm=TRUE)
hyharm$SR <- as.numeric(hyharm$SR)
hyharm$SR.z <- (hyharm$SR - mean(hyharm$SR))/sd(hyharm$SR)
hyharm$rTPJ_outcome <- as.numeric(hyharm$rTPJ_outcome)
hyharm$dmPFC_outcome <- as.numeric(hyharm$dmPFC_outcome)
hyharm$Precuneus_outcome <- as.numeric(hyharm$Precuneus_outcome)
hyharm$actor_rTPJ <- as.numeric(hyharm$actor_rTPJ)
hyharm$actor_dmPFC <- as.numeric(hyharm$actor_dmPFC)
hyharm$actor_Precuneus <- as.numeric(hyharm$actor_Precuneus)
hyharm$partner_rTPJ <- as.numeric(hyharm$partner_rTPJ)
hyharm$partner_dmPFC <- as.numeric(hyharm$partner_dmPFC)
hyharm$partner_Precuneus <- as.numeric(hyharm$partner_Precuneus)
hyharm$rTPJ_outcome.z <- (hyharm$rTPJ_outcome - mean(hyharm$rTPJ_outcome, na.rm = TRUE))/sd(hyharm$rTPJ_outcome, na.rm = TRUE) 
hyharm$dmPFC_outcome.z <- (hyharm$dmPFC_outcome - mean(hyharm$dmPFC_outcome, na.rm = TRUE))/sd(hyharm$dmPFC_outcome, na.rm = TRUE) 
hyharm$Precuneus_outcome.z <- (hyharm$Precuneus_outcome - mean(hyharm$Precuneus_outcome, na.rm = TRUE))/sd(hyharm$Precuneus_outcome, na.rm = TRUE) 
hyharm$actor_rTPJ.z <- (hyharm$actor_rTPJ - mean(hyharm$actor_rTPJ, na.rm = TRUE))/sd(hyharm$actor_rTPJ, na.rm = TRUE) 
hyharm$partner_rTPJ.z <- (hyharm$partner_rTPJ - mean(hyharm$partner_rTPJ, na.rm = TRUE))/sd(hyharm$partner_rTPJ, na.rm = TRUE) 
hyharm$actor_dmPFC.z <- (hyharm$actor_dmPFC - mean(hyharm$actor_dmPFC, na.rm = TRUE))/sd(hyharm$actor_dmPFC, na.rm = TRUE) 
hyharm$partner_dmPFC.z <- (hyharm$partner_dmPFC - mean(hyharm$partner_dmPFC, na.rm = TRUE))/sd(hyharm$partner_dmPFC, na.rm = TRUE) 
hyharm$actor_Precuneus.z <- (hyharm$actor_Precuneus - mean(hyharm$actor_Precuneus, na.rm = TRUE))/sd(hyharm$actor_Precuneus, na.rm = TRUE) 
hyharm$partner_Precuneus.z <- (hyharm$partner_Precuneus - mean(hyharm$partner_Precuneus, na.rm = TRUE))/sd(hyharm$partner_Precuneus, na.rm = TRUE) 

#______________________________BEHAVIORAL MODELS________________________________________________________________________________________________________________________________________

#___________________________________null model selection____________________________________________________________________________________________________________
null_behav1 <- glmer(Actor_outcome ~ 1 + (1|Pair_id), data = hyharm, family = binomial, na.action = na.omit, control = glmerControl(optimizer = "bobyqa"))
null_behav2 <- glmer(Actor_outcome ~ 1 + (1+Trial.z|Pair_id), data = hyharm, family = binomial, na.action = na.omit, control = glmerControl(optimizer = "bobyqa"))

anova(null_behav1, null_behav2)

#Models without questionnaires

apim_behav1 <- glmer(Actor_outcome ~ Actor_predictor + Reward + Partner_predictor + Run
                     + (1|Pair_id), data = hyharm, family = binomial, na.action = na.omit, control = glmerControl(optimizer = "bobyqa"))

apim_behav2 <- glmer(Actor_outcome ~ Actor_predictor*Reward + Partner_predictor + Run
                     + (1|Pair_id), data = hyharm, family = binomial, na.action = na.omit, control = glmerControl(optimizer = "bobyqa"))
tab_model(apim_behav2)
summary(apim_behav2)    #final sim model
tab_model(apim_behav2, file = "model_table_behav_sim.doc")

apim_behav3 <- glmer(Actor_outcome ~ Actor_predictor + Partner_predictor*Reward + Run
                     + (1|Pair_id), data = hyharm, family = binomial, na.action = na.omit, control = glmerControl(optimizer = "bobyqa"))

apim_behav4 <- glmer(Actor_outcome ~ Actor_predictor*Reward + Partner_predictor*Reward + Run
                     + (1|Pair_id), data = hyharm, family = binomial, na.action = na.omit, control = glmerControl(optimizer = "bobyqa"))

apim_behav5 <- glmer(Actor_outcome ~ Actor_predictor*Reward + Partner_predictor*Reward + Actor_predictor*Run
                     + (1|Pair_id), data = hyharm, family = binomial, na.action = na.omit, control = glmerControl(optimizer = "bobyqa"))
tab_model(apim_behav5)
summary(apim_behav5)    #final real model
tab_model(apim_behav5, file = "model_table_behav_real.doc")

apim_behav6 <- glmer(Actor_outcome ~ Actor_predictor*Reward + Partner_predictor*Reward + Partner_predictor*Run
                     + (1|Pair_id), data = hyharm, family = binomial, na.action = na.omit, control = glmerControl(optimizer = "bobyqa"))

apim_behav7 <- glmer(Actor_outcome ~ Actor_predictor*Reward + Partner_predictor*Reward + Partner_predictor*Run + Actor_predictor*Run
                     + (1|Pair_id), data = hyharm, family = binomial, na.action = na.omit, control = glmerControl(optimizer = "bobyqa"))


anova(apim_behav1, apim_behav2, apim_behav3, apim_behav4, apim_behav5, apim_behav6, apim_behav7) #real
anova(apim_behav5, apim_behav7)

#Models with questionnaires for real interaction blocks

apim_quest1 <- glmer(Actor_outcome ~ Actor_predictor*Reward + Partner_predictor*Reward + Actor_predictor*Run 
               + BPAQ.z + SQ.z + SR.z + SP.z + (1|Pair_id), data = hyharm, family = binomial, na.action = na.omit, control = glmerControl(optimizer = "bobyqa"))

apim_quest2 <- glmer(Actor_outcome ~ Actor_predictor*Reward + Partner_predictor*Reward + Actor_predictor*Run 
               + BPAQ.z + SQ.z + SR.z + SP.z*Partner_predictor + (1|Pair_id), data = hyharm, family = binomial, na.action = na.omit, control = glmerControl(optimizer = "bobyqa"))
summary(apim_quest2)
tab_model(apim_quest2)  #final real quest model
tab_model(apim_quest2, file = "model_table_quest_real.doc")

apim_quest3 <- glmer(Actor_outcome ~ Actor_predictor*Reward + Partner_predictor*Reward + Actor_predictor*Run 
                     + BPAQ.z*Partner_predictor + SQ.z + SR.z + SP.z + (1|Pair_id), data = hyharm, family = binomial, na.action = na.omit, control = glmerControl(optimizer = "bobyqa"))

apim_quest4 <- glmer(Actor_outcome ~ Actor_predictor*Reward + Partner_predictor*Reward + Actor_predictor*Run 
               + BPAQ.z*Partner_predictor + SQ.z + SR.z + SP.z*Partner_predictor + (1|Pair_id), data = hyharm, family = binomial, na.action = na.omit, control = glmerControl(optimizer = "bobyqa"))

apim_quest5 <- glmer(Actor_outcome ~ Actor_predictor*Reward + Partner_predictor*Reward + Actor_predictor*Run 
                + BPAQ.z + SQ.z*Reward + SR.z  + SP.z + (1|Pair_id), data = hyharm, family = binomial, na.action = na.omit, control = glmerControl(optimizer = "bobyqa"))

apim_quest6 <- glmer(Actor_outcome ~ Actor_predictor*Reward + Partner_predictor*Reward + Actor_predictor*Run 
                + BPAQ.z + SQ.z + SR.z*Reward  + SP.z + (1|Pair_id), data = hyharm, family = binomial, na.action = na.omit, control = glmerControl(optimizer = "bobyqa"))

apim_quest7 <- glmer(Actor_outcome ~ Actor_predictor*Reward + Partner_predictor*Reward + Actor_predictor*Run 
                + BPAQ.z + SQ.z*Reward + SR.z*Reward  + SP.z + (1|Pair_id), data = hyharm, family = binomial, na.action = na.omit, control = glmerControl(optimizer = "bobyqa"))

apim_quest8 <- glmer(Actor_outcome ~ Actor_predictor*Reward + Partner_predictor*Reward + Actor_predictor*Run 
               + BPAQ.z*Partner_predictor + SQ.z*Reward + SR.z + SP.z + (1|Pair_id), data = hyharm, family = binomial, na.action = na.omit, control = glmerControl(optimizer = "bobyqa"))

apim_quest9 <- glmer(Actor_outcome ~ Actor_predictor*Reward + Partner_predictor*Reward + Actor_predictor*Run 
               + BPAQ.z*Partner_predictor + SQ.z + SR.z*Reward + SP.z + (1|Pair_id), data = hyharm, family = binomial, na.action = na.omit, control = glmerControl(optimizer = "bobyqa"))

apim_quest10 <- glmer(Actor_outcome ~ Actor_predictor*Reward + Partner_predictor*Reward + Actor_predictor*Run 
               + BPAQ.z + SQ.z*Reward + SR.z + SP.z*Partner_predictor + (1|Pair_id), data = hyharm, family = binomial, na.action = na.omit, control = glmerControl(optimizer = "bobyqa"))

apim_quest11 <- glmer(Actor_outcome ~ Actor_predictor*Reward + Partner_predictor*Reward + Actor_predictor*Run 
                + BPAQ.z + SQ.z+ SR.z*Reward + SP.z*Partner_predictor + (1|Pair_id), data = hyharm, family = binomial, na.action = na.omit, control = glmerControl(optimizer = "bobyqa"))

apim_quest12 <- glmer(Actor_outcome ~ Actor_predictor*Reward + Partner_predictor*Reward + Actor_predictor*Run 
                + BPAQ.z*Partner_predictor + SQ.z*Reward + SR.z + SP.z*Partner_predictor + (1|Pair_id), data = hyharm, family = binomial, na.action = na.omit, control = glmerControl(optimizer = "bobyqa"))

apim_quest13 <- glmer(Actor_outcome ~ Actor_predictor*Reward + Partner_predictor*Reward + Actor_predictor*Run 
                + BPAQ.z*Partner_predictor + SQ.z+ SR.z*Reward  + SP.z*Partner_predictor + (1|Pair_id), data = hyharm, family = binomial, na.action = na.omit, control = glmerControl(optimizer = "bobyqa"))

apim_quest14 <- glmer(Actor_outcome ~ Actor_predictor*Reward + Partner_predictor*Reward + Actor_predictor*Run 
                + BPAQ.z*Partner_predictor + SQ.z*Reward + SR.z*Reward  + SP.z + (1|Pair_id), data = hyharm, family = binomial, na.action = na.omit, control = glmerControl(optimizer = "bobyqa"))

apim_quest15 <- glmer(Actor_outcome ~ Actor_predictor*Reward + Partner_predictor*Reward + Actor_predictor*Run 
                + BPAQ.z + SQ.z*Reward + SR.z*Reward  + SP.z*Partner_predictor + (1|Pair_id), data = hyharm, family = binomial, na.action = na.omit, control = glmerControl(optimizer = "bobyqa"))

apim_quest16 <- glmer(Actor_outcome ~ Actor_predictor*Reward + Partner_predictor*Reward + Actor_predictor*Run 
                + BPAQ.z*Partner_predictor + SQ.z*Reward + SR.z*Reward  + SP.z*Partner_predictor + (1|Pair_id), data = hyharm, family = binomial, na.action = na.omit, control = glmerControl(optimizer = "bobyqa"))

anova(apim_quest1, apim_quest2, apim_quest3, apim_quest4, apim_quest5, apim_quest6, apim_quest7, apim_quest8, 
      apim_quest9, apim_quest10, apim_quest11, apim_quest12, apim_quest13, apim_quest14, apim_quest15, apim_quest16)
anova(apim_quest2, apim_quest4)

#models with questionnaires for simulated interaction blocks

apim_quest1 <- glmer(Actor_outcome ~ Actor_predictor*Reward + Partner_predictor + Run + BPAQ.z + SQ.z + SR.z + SP.z
                        + (1|Pair_id), data = hyharm, family = binomial, na.action = na.omit, control = glmerControl(optimizer = "bobyqa"))
summary(apim_quest1)
tab_model(apim_quest1)   #final sim quest model
tab_model(apim_quest1, file = "model_table_quest_sim.doc")

apim_quest2 <- glmer(Actor_outcome ~ Actor_predictor*Reward + Partner_predictor + Run + BPAQ.z + SQ.z + SR.z + SP.z*Partner_predictor
                     + (1|Pair_id), data = hyharm, family = binomial, na.action = na.omit, control = glmerControl(optimizer = "bobyqa"))

apim_quest3 <- glmer(Actor_outcome ~ Actor_predictor*Reward + Partner_predictor + Run + BPAQ.z*Partner_predictor + SQ.z + SR.z + SP.z
                     + (1|Pair_id), data = hyharm, family = binomial, na.action = na.omit, control = glmerControl(optimizer = "bobyqa"))

apim_quest4 <- glmer(Actor_outcome ~ Actor_predictor*Reward + Partner_predictor + Run + BPAQ.z*Partner_predictor + SQ.z + SR.z + SP.z*Partner_predictor
                    + (1|Pair_id), data = hyharm, family = binomial, na.action = na.omit, control = glmerControl(optimizer = "bobyqa"))

apim_quest5 <- glmer(Actor_outcome ~ Actor_predictor*Reward + Partner_predictor + Run + BPAQ.z + SQ.z*Reward + SR.z + SP.z
                    + (1|Pair_id), data = hyharm, family = binomial, na.action = na.omit, control = glmerControl(optimizer = "bobyqa"))

apim_quest6 <- glmer(Actor_outcome ~ Actor_predictor*Reward + Partner_predictor + Run + BPAQ.z + SQ.z+ SR.z*Reward + SP.z
                     + (1|Pair_id), data = hyharm, family = binomial, na.action = na.omit, control = glmerControl(optimizer = "bobyqa"))

apim_quest7 <- glmer(Actor_outcome ~ Actor_predictor*Reward + Partner_predictor + Run + BPAQ.z + SQ.z*Reward + SR.z*Reward + SP.z
                     + (1|Pair_id), data = hyharm, family = binomial, na.action = na.omit, control = glmerControl(optimizer = "bobyqa"))

apim_quest8 <- glmer(Actor_outcome ~ Actor_predictor*Reward + Partner_predictor + Run + BPAQ.z*Partner_predictor + SQ.z*Reward + SR.z + SP.z
                     + (1|Pair_id), data = hyharm, family = binomial, na.action = na.omit, control = glmerControl(optimizer = "bobyqa"))

apim_quest9 <- glmer(Actor_outcome ~ Actor_predictor*Reward + Partner_predictor + Run + BPAQ.z*Partner_predictor + SQ.z + SR.z*Reward + SP.z
                     + (1|Pair_id), data = hyharm, family = binomial, na.action = na.omit, control = glmerControl(optimizer = "bobyqa"))

apim_quest10 <- glmer(Actor_outcome ~ Actor_predictor*Reward + Partner_predictor + Run + BPAQ.z + SQ.z*Reward + SR.z + SP.z*Partner_predictor
                     + (1|Pair_id), data = hyharm, family = binomial, na.action = na.omit, control = glmerControl(optimizer = "bobyqa"))

apim_quest11 <- glmer(Actor_outcome ~ Actor_predictor*Reward + Partner_predictor + Run + BPAQ.z + SQ.z + SR.z*Reward + SP.z*Partner_predictor
                      + (1|Pair_id), data = hyharm, family = binomial, na.action = na.omit, control = glmerControl(optimizer = "bobyqa"))

apim_quest12 <- glmer(Actor_outcome ~ Actor_predictor*Reward + Partner_predictor + Run + BPAQ.z*Partner_predictor + SQ.z*Reward + SR.z + SP.z*Partner_predictor
                      + (1|Pair_id), data = hyharm, family = binomial, na.action = na.omit, control = glmerControl(optimizer = "bobyqa"))

apim_quest13 <- glmer(Actor_outcome ~ Actor_predictor*Reward + Partner_predictor + Run + BPAQ.z*Partner_predictor + SQ.z + SR.z*Reward + SP.z*Partner_predictor
                      + (1|Pair_id), data = hyharm, family = binomial, na.action = na.omit, control = glmerControl(optimizer = "bobyqa"))

apim_quest14 <- glmer(Actor_outcome ~ Actor_predictor*Reward + Partner_predictor + Run + BPAQ.z*Partner_predictor + SQ.z*Reward + SR.z*Reward + SP.z
                      + (1|Pair_id), data = hyharm, family = binomial, na.action = na.omit, control = glmerControl(optimizer = "bobyqa"))

apim_quest15 <- glmer(Actor_outcome ~ Actor_predictor*Reward + Partner_predictor + Run + BPAQ.z + SQ.z*Reward + SR.z*Reward + SP.z*Partner_predictor
                      + (1|Pair_id), data = hyharm, family = binomial, na.action = na.omit, control = glmerControl(optimizer = "bobyqa"))

apim_quest16 <- glmer(Actor_outcome ~ Actor_predictor*Reward + Partner_predictor + Run + BPAQ.z*Partner_predictor + SQ.z*Reward + SR.z*Reward + SP.z*Partner_predictor
                      + (1|Pair_id), data = hyharm, family = binomial, na.action = na.omit, control = glmerControl(optimizer = "bobyqa"))

anova(apim_quest1, apim_quest2, apim_quest3, apim_quest4, apim_quest5, apim_quest6, apim_quest7, apim_quest8, 
      apim_quest9, apim_quest10, apim_quest11, apim_quest12, apim_quest13, apim_quest14, apim_quest15, apim_quest16)

#post-hoc tests

pairs(emmeans(apim_behav5, ~ Reward), adjust = "tukey", type = "response")
pairs(emmeans(apim_behav2, ~ Reward), adjust = "tukey", type = "response")

emmeans(apim_behav5, pairwise ~ Partner_predictor|Reward, adjust = "tukey", type = "response")
emmeans(apim_behav5, pairwise ~ Reward|Partner_predictor, adjust = "tukey", type = "response")

emmeans(apim_behav5, pairwise ~ Run|Actor_predictor, adjust = "tukey", type = "response")
emmeans(apim_behav5, pairwise ~ Actor_predictor|Run, adjust = "tukey", type = "response")

emmeans(apim_behav2, pairwise ~ Actor_predictor|Reward, adjust = "tukey", type = "response")
emmeans(apim_behav2, pairwise ~ Reward|Actor_predictor, adjust = "tukey", type = "response")

emtrends(apim_quest2, pairwise ~ Partner_predictor, var = "SP.z")
emmeans(apim_quest1, pairwise ~ Actor_predictor|Reward, adjust = "tukey", type = "response")
#___________________________________Plotting_____________________________________________________________________________________

#Plotting interaction Partner_predictor*Reward
summary(apim_behav5)
emm_reward_partner <- emmeans(apim_behav5, ~ Partner_predictor*Reward, type = "response")
emm_df <- as.data.frame(emm_reward_partner)

A <- ggplot(emm_df, aes(x = as.factor(Reward),y = prob, group = Partner_predictor, 
           color = Partner_predictor,linetype = Partner_predictor)) + geom_line(linewidth = 1.3) + geom_point(size = 3.5) +
           geom_errorbar(aes(ymin = asymp.LCL, ymax = asymp.UCL), width = 0.12, linewidth = 0.8) +
           scale_color_manual(values = c("No-provocation" = "blue", "Provocation" = "red")) +
           scale_linetype_manual(values = c("No-provocation" = "solid","Provocation" = "dashed")) +
           labs(x = "Reward", y = "Probability of Aggression", color = "Partner condition", linetype = "Partner condition") + 
           theme_prism(base_size = 16) + theme(axis.title = element_text(size = 17,face = "bold"),axis.text = element_text(size = 15,color = "black"),
                 legend.position = "top",legend.title = element_text(size = 15, face = "bold"),
                 legend.text = element_text(size = 14),axis.line = element_line(linewidth = 0.8),
                 panel.border = element_rect(fill = NA,linewidth = 0.8),plot.margin = margin(15, 15, 15, 15)) +
           annotate("segment",x = 1,xend = 2,y = 0.55,yend = 0.55,linewidth = 0.6) +
           annotate("segment",x = 1,xend = 1,y = 0.55,yend = 0.52,linewidth = 0.6) +
           annotate("segment",x = 2,xend = 2,y = 0.55,yend = 0.52,linewidth = 0.6) +
           annotate("text",x = 1.5,y = 0.56,label = "***",size = 6) +
           annotate("segment",x = 2,xend = 3,y = 0.90,yend = 0.90,linewidth = 0.6) +
           annotate("segment",x = 2,xend = 2,y = 0.90,yend = 0.87,linewidth = 0.6) +
           annotate("segment",x = 3,xend = 3,y = 0.90,yend = 0.87,linewidth = 0.6) +
           annotate("text",x = 2.5,y = 0.91,label = "***",size = 6) +
           annotate("segment",x = 1,xend = 3,y = 0.99,yend = 0.99,linewidth = 0.6) +
           annotate("segment",x = 1,xend = 1,y = 0.99,yend = 0.96,linewidth = 0.6) +
           annotate("segment",x = 3,xend = 3,y = 0.99,yend = 0.96,linewidth = 0.6) +
           annotate("text",x = 2,y = 1.00,label = "***",size = 6) +
           annotate("text",x = 0.89,y = 0.01,label = "*",size = 6) +
           annotate("text",x = 3.20,y = 0.90,label = "***",size = 6) +
           coord_cartesian(ylim = c(0, 1))
plot(A)

#Plotting main effect of reward (sim)

emm_reward_sim <- emmeans(apim_behav2, ~ Reward, type = "response")
emm_df <- as.data.frame(emm_reward_sim)

emm_df$Reward <- factor(emm_df$Reward,levels = c("Self>Other","Equal","Other>Self"))

sig_df <- data.frame(group1 = c("Self>Other","Self>Other","Equal"),
                     group2 = c("Equal","Other>Self","Other>Self"),
                     x1 = c(1,1,2),x2 = c(2,3,3),label = c("***","***","***"),
                     y.position = c(0.88,0.94,0.99))

B <- ggplot(emm_df,aes(x = Reward,y = prob,fill = Reward,pattern = Reward)) +
            geom_col_pattern(width = 0.42,color = "black",linewidth = 0.8,
            pattern_fill = "black",pattern_colour = "black",pattern_alpha = 0.25,pattern_density = 0.15,pattern_spacing = 0.06) +
            geom_errorbar(aes(ymin = asymp.LCL,ymax = asymp.UCL),width = 0.08,linewidth = 0.8) +
            scale_fill_manual(values = c("Self>Other" = "#8EC9E8","Equal" = "#C7D34A","Other>Self" = "#C44E52")) +
            scale_pattern_manual(values = c("Self>Other" = "stripe","Equal" = "none","Other>Self" = "pch")) +
            labs(x = "Reward",y = "Probability of Aggression",fill = "Reward",pattern = "Reward") +
            coord_cartesian(ylim = c(0,1.06)) + theme_prism(base_size = 16) +
            theme(axis.title = element_text(size = 17,face = "bold"),axis.text = element_text(size = 15,color = "black"),
            legend.position = "top",legend.title = element_text(size = 15,face = "bold"),
            legend.text = element_text(size = 14),axis.line = element_line(linewidth = 0.8),
            panel.border = element_rect(fill = NA,linewidth = 0.8),plot.margin = margin(15,15,15,15)) +
            annotate("segment",x = 1.0,xend = 2.0,y = 0.60,yend = 0.60,linewidth = 0.6) +
            annotate("segment",x = 1.0,xend = 1.0,y = 0.60,yend = 0.57,linewidth = 0.6) +
            annotate("segment",x = 2.0,xend = 2.0,y = 0.60,yend = 0.57,linewidth = 0.6) +
            annotate("text",x = 1.5,y = 0.61,label = "***",size = 6) +
            annotate("segment",x = 2.0,xend = 3.0,y = 1.00,yend = 1.00,linewidth = 0.6) +
            annotate("segment",x = 2.0,xend = 2.0,y = 1.00,yend = 0.97,linewidth = 0.6) +
            annotate("segment",x = 3.0,xend = 3.0,y = 1.00,yend = 0.97,linewidth = 0.6) +
            annotate("text",x = 2.5,y = 1.01,label = "***",size = 6) +
            annotate("segment",x = 1.0,xend = 3.0,y = 1.05,yend = 1.05,linewidth = 0.6) +
            annotate("segment",x = 1.0,xend = 1.0,y = 1.05,yend = 1.02,linewidth = 0.6) +
            annotate("segment",x = 3.0,xend = 3.0,y = 1.05,yend = 1.02,linewidth = 0.6) +
            annotate("text",x = 2,y = 1.06,label = "***",size = 6)
plot(B)

#Plotting interaction Actor_predictor*Run
emm_actor_run <- emmeans(apim_behav5,~ Actor_predictor*Run,type = "response")
emm_df <- as.data.frame(emm_actor_run)

emm_df$Actor_predictor <- factor(emm_df$Actor_predictor,levels = c("Self-harm", "Aggression"))

C <- ggplot(emm_df,aes(x = as.factor(Run),y = prob,fill = Actor_predictor,pattern = Actor_predictor)) +
  geom_col_pattern(position = position_dodge(width = 0.7),width = 0.45,color = "black",linewidth = 0.8,
                   pattern_fill = "black",pattern_colour = "black",pattern_alpha = 0.25,pattern_density = 0.15,pattern_spacing = 0.06) +
  geom_errorbar(aes(ymin = asymp.LCL,ymax = asymp.UCL),width = 0.10,linewidth = 0.8,position = position_dodge(width = 0.7)) +
  scale_fill_manual(values = c("Self-harm" = "blue","Aggression" = "red")) +
  scale_pattern_manual(values = c("Self-harm" = "none","Aggression" = "stripe")) +
  labs(x = "Run",y = "Probability of Aggression",fill = "Actor condition",pattern = "Actor condition") +
  theme_prism(base_size = 16) +theme(axis.title = element_text(size = 17,face = "bold"),
                                     axis.text = element_text(size = 15,color = "black"),
                                     legend.position = "top",legend.title = element_text(size = 15,face = "bold"),
                                     legend.text = element_text(size = 14),
                                     axis.line = element_line(linewidth = 0.8),panel.border = element_rect(fill = NA,linewidth = 0.8),plot.margin = margin(15, 15, 15, 15)) +
  annotate("segment",x = 1.18,xend = 2.17,y = 0.78,yend = 0.78,linewidth = 0.6) +
  annotate("segment",x = 1.18,xend = 1.18,y = 0.78,yend = 0.75,linewidth = 0.6) +
  annotate("segment",x = 2.17,xend = 2.17,y = 0.78,yend = 0.75,linewidth = 0.6) +
  annotate("text",x = 1.67,y = 0.79,label = "***",size = 6) +
  annotate("segment",x = 1.83,xend = 2.17,y = 0.90,yend = 0.90,linewidth = 0.6) +
  annotate("segment",x = 1.83,xend = 1.83,y = 0.90,yend = 0.87,linewidth = 0.6) +
  annotate("segment",x = 2.17,xend = 2.17,y = 0.90,yend = 0.87,linewidth = 0.6) +
  annotate("text",x = 2.00,y = 0.91,label = "**",size = 6)
plot(C)

# Blank plot
D <- ggplot() + theme_void() + theme(panel.background = element_rect(fill = "white", color = NA),
                                     plot.background = element_rect(fill = "white", color = NA),
                                     plot.margin = margin(30, 30, 30, 30))

A <- A + theme(plot.margin = margin(10, 30, 10, 10))
B <- B + theme(plot.margin = margin(10, 10, 10, 30))
C <- C + theme(plot.margin = margin(10, 30, 10, 10))
D <- D + theme(plot.margin = margin(10, 10, 10, 30))

combined_plot <- ggarrange(A, B, C, D,ncol = 2,nrow = 2,labels = c("a)", "b)", "c)", ""),
                           align = "hv",legend = "top",widths = c(1, 1),heights = c(1, 1),font.label = list(size = 24))

combined_plot <- combined_plot + theme(plot.margin = margin(30, 30, 30, 30))
plot(combined_plot)

ggsave("combined_plot1.tiff",plot = combined_plot,width = 18, height = 14, units = "in", dpi = 300, device = "tiff")

#plot interaction between Sensitivity to Punishment and Partner
ef2 <- effect(term = "Partner_predictor*SP.z", apim_quest2, multiline = TRUE)
fig3 <- as.data.frame(ef2)
Figure3 <- ggplot(fig3, aes(SP.z, fit, group = Partner_predictor)) +
  geom_line(aes(color = Partner_predictor, linetype = Partner_predictor), alpha = 1, size = 1.2) +
  geom_ribbon(aes(ymin = fit - se, ymax = fit + se, fill = Partner_predictor), alpha = 0.3) +
  labs(x = expression(bold("Sensitivity to punishment (SP z scores)")), y = expression(bold("Probability of Aggression")), 
       title = expression(bold("Partner effect X Sensitivity to punishment on Aggression"))) +
  scale_color_manual(values = c("blue", "red"), name = expression(bold("Partner effect")), 
                     labels = c("No-provocation", "Provocation")) +
  scale_fill_manual(values = c("blue", "red"), name = expression(bold("95% CI")), 
                    labels = c("No-provocation", "Provocation")) +
  scale_linetype_manual(values = c("solid", "dashed"), name = expression(bold("Partner effect")), 
                        labels = c("No-provocation", "Provocation")) + theme_prism() +
  theme(legend.position = "right",
        legend.text = element_text(size = 18),
        legend.title = element_text(size = 18),
        axis.title.x = element_text(size = 18),
        axis.title.y = element_text(size = 18),
        axis.text.x = element_text(size = 18),
        axis.text.y = element_text(size = 18),
        plot.title = element_text(size = 22, face = "bold", hjust = 0.3))
plot(Figure3)

#plot effect of SQ.z (real)
ef1 <- effect("SQ.z", apim_quest2, KR=T)
y <- as.data.frame(ef1)
g <- ggplot(y, aes(SQ.z, fit)) + geom_line(size = 1.2, aes(color = "blue4")) + geom_ribbon(aes(ymin=fit-se, ymax=fit+se), fill = "blue4", alpha = 0.3)
g1 <- g + theme(axis.text=element_text(size=14), axis.text.x = element_text(face="bold"),
                axis.title=element_text(size=16,face="bold")) + theme(plot.title = element_text(size=20, face = "bold", hjust = 0.5))
A1 <- g1 + theme_prism() + labs(x="Selfishness (SQ z scores)", y="Predicted probability of Aggression") + ggtitle("Effect of selfishness (SQ) on Aggression") + scale_color_manual(values=c("blue4")) + theme(legend.position = "none")
plot(A1)

#plot effect of SR.z (real)
ef1 <- effect("SR.z", apim_quest2, KR=T)
y <- as.data.frame(ef1)
g <- ggplot(y, aes(SR.z, fit)) + geom_line(size = 1.2, aes(color = "blue4")) + geom_ribbon(aes(ymin=fit-se, ymax=fit+se), fill = "blue4", alpha = 0.3)
g1 <- g + theme(axis.text=element_text(size=14), axis.text.x = element_text(face="bold"),
                axis.title=element_text(size=16,face="bold")) + theme(plot.title = element_text(size=20, face = "bold", hjust = 0.5))
B1<- g1 + theme_prism() + labs(x="Sensitivity to Reward (SR z scores)", y="Predicted probability of Aggression") + ggtitle("Effect of sensitivity to reward (SR) on Aggression") + scale_color_manual(values=c("blue4")) + theme(legend.position = "none")
plot(B1)

C1 <- ggplot() + theme_void() + theme(panel.background = element_rect(fill = "white", color = NA),
                                      plot.background = element_rect(fill = "white", color = NA),
                                      plot.margin = margin(30, 30, 30, 30))

ggsave("Figure3.tiff", Figure3, width = 10, height = 8, dpi = 300)

#plot effect of BPAQ.z (sim)
ef1 <- effect("BPAQ.z", apim_quest1, KR=T)
y <- as.data.frame(ef1)
g <- ggplot(y, aes(BPAQ.z, fit)) + geom_line(size = 1.2, aes(color = "blue4")) + geom_ribbon(aes(ymin=fit-se, ymax=fit+se), fill = "blue4", alpha = 0.3)
g1 <- g + theme(axis.text=element_text(size=14), axis.text.x = element_text(face="bold"),
                                 axis.title=element_text(size=16,face="bold")) + theme(plot.title = element_text(size=20, face = "bold", hjust = 0.5))
C2 <- g1 +  theme_prism() + labs(x="Trait aggression (BPAQ z scores)", y="Predicted probability of Aggression") + ggtitle("Effect of trait aggression (BPAQ) on Aggression") + scale_color_manual(values=c("blue4")) + theme(legend.position = "none")
plot(C2)

#plot effect of SQ.z (sim)
ef1 <- effect("SQ.z", apim_quest1, KR=T)
y <- as.data.frame(ef1)
g <- ggplot(y, aes(SQ.z, fit)) + geom_line(size = 1.2, aes(color = "blue4")) + geom_ribbon(aes(ymin=fit-se, ymax=fit+se), fill = "blue4", alpha = 0.3)
g1 <- g + theme(axis.text=element_text(size=14), axis.text.x = element_text(face="bold"),
                                axis.title=element_text(size=16,face="bold")) + theme(plot.title = element_text(size=20, face = "bold", hjust = 0.5))
A2 <- g1 + theme_prism()  + labs(x="Selfishness (SQ z scores)", y="Predicted probability of Aggression") + ggtitle("Effect of selfishness (SQ) on Aggression") + scale_color_manual(values=c("blue4")) + theme(legend.position = "none")
plot(A2)

#plot effect of SR.z (sim)
ef1 <- effect("SR.z", apim_quest1, KR=T)
y <- as.data.frame(ef1)
g <- ggplot(y, aes(SR.z, fit)) + geom_line(size = 1.2, aes(color = "blue4")) + geom_ribbon(aes(ymin=fit-se, ymax=fit+se), fill = "blue4", alpha = 0.3)
g1 <- g  + theme(axis.text=element_text(size=14), axis.text.x = element_text(face="bold"),
                                axis.title=element_text(size=16,face="bold")) + theme(plot.title = element_text(size=20, face = "bold", hjust = 0.5))
B2<- g1 + theme_prism() + labs(x="Sensitivity to Reward (SR z scores)", y="Predicted probability of Aggression") + ggtitle("Effect of sensitivity to reward (SR) on Aggression") + scale_color_manual(values=c("blue4")) + theme(legend.position = "none")
plot(B2)

# Combine plots
A1 <- A1 + labs(tag = "a)") + theme(legend.position = "none", plot.margin = margin(10, 10, 10, 10))
B1 <- B1 + labs(tag = "c)") + theme(legend.position = "none", plot.margin = margin(10, 10, 10, 10))
C1 <- C1 + labs(tag = "") + theme(legend.position = "none", plot.margin = margin(10, 10, 10, 10))
A2 <- A2 + labs(tag = "b)") + theme(legend.position = "none", plot.margin = margin(10, 10, 10, 10))
B2 <- B2 + labs(tag = "d)") + theme(legend.position = "none", plot.margin = margin(10, 10, 10, 10))
C2 <- C2 + labs(tag = "e)") + theme(legend.position = "none", plot.margin = margin(10, 10, 10, 10))
row1 <- A1 + A2
row2 <- B1 + B2
row3 <- C1 + C2

final_plot <- (row1 / row2 / row3) + plot_layout(guides = "collect") &
               theme(legend.position = "none", 
                plot.margin = margin(t = 10, r = 30, b = 10, l = 10), axis.text = element_text(size = 12),
                axis.title = element_text(size = 14), plot.title = element_text(size = 14, face = "bold"),
                strip.text = element_text(size = 14, face = "bold"),
                plot.tag = element_text(face = "bold", size = 14))
print(final_plot)
ggsave("final_plot1.png", final_plot, width = 13, height = 12, dpi = 300)

#______________________________NEURAL MODELS________________________________________________________________________________________________________________________________________

# ________________________Null models selection_______________________________________________________________________________________________________________________________________

null_func1 <- lmer(rTPJ_outcome.z ~ 1 + (1|Pair_id), data = hyharm)
null_func2 <- lmer(rTPJ_outcome.z ~ 1 + (1 + Trial.z|Pair_id), data = hyharm)

anova(null_func1, null_func2)

null_func1 <- lmer(dmPFC_outcome.z ~ 1 + (1|Pair_id), data = hyharm)
null_func2 <- lmer(dmPFC_outcome.z ~ 1 + (1 + Trial.z|Pair_id), data = hyharm)
anova(null_func1, null_func2)

null_func1 <- lmer(Precuneus_outcome.z ~ 1 + (1|Pair_id), data = hyharm)
null_func2 <- lmer(Precuneus_outcome.z ~ 1 + (1 + Trial.z|Pair_id), data = hyharm)
anova(null_func1, null_func2)

shapiro.test(residuals(null_func1))
shapiro.test(residuals(null_func2))

# ________________________Neural models_______________________________________________________________________________________________________________________________________

m_rTPJ <- rlmer(rTPJ_outcome.z ~ actor_rTPJ.z + partner_rTPJ.z + (1|Pair_id), 
                data = hyharm, na.action = na.omit)
tab_model(m_rTPJ, show.se = TRUE, show.stat = "t")
tab_model(m_rTPJ,show.se = TRUE,show.stat = TRUE,show.p = TRUE,show.ci = FALSE, file = "model_table_rTPJ.doc")

m_dmPFC <- rlmer(dmPFC_outcome.z ~ actor_dmPFC.z + partner_dmPFC.z + (1+Trial.z|Pair_id), #real
                 data = hyharm, na.action = na.omit)
tab_model(m_dmPFC, show.se = TRUE, show.stat = "t")
tab_model(m_dmPFC,show.se = TRUE,show.stat = TRUE,show.p = TRUE,show.ci = FALSE, file = "model_table_dmPFC.doc")

m_dmPFC <- rlmer(dmPFC_outcome.z ~ actor_dmPFC.z + partner_dmPFC.z + (1|Pair_id),  #sim
                 data = hyharm, na.action = na.omit)
tab_model(m_dmPFC, show.se = TRUE, show.stat = "t")
tab_model(m_dmPFC,show.se = TRUE,show.stat = TRUE,show.p = TRUE,show.ci = FALSE, file = "model_table_dmPFC.doc")

m_PCu<- rlmer(Precuneus_outcome.z ~ actor_Precuneus.z + partner_Precuneus.z + (1|Pair_id),
              data = hyharm, na.action = na.omit)
tab_model(m_PCu, show.se = TRUE, show.stat = "t")
tab_model(m_PCu,show.se = TRUE,show.stat = TRUE,show.p = TRUE,show.ci = FALSE, file = "model_table_PCu.doc")

#----------------------------------------Brain-behavioral model----------------------------------------------

apim_brain_behav <- glmer(Actor_outcome ~ actor_rTPJ.z + partner_rTPJ.z + actor_dmPFC.z + partner_dmPFC.z + actor_Precuneus.z
                          + partner_Precuneus.z ++ (1|Pair_id), data = hyharm, family = binomial, na.action = na.omit, 
                          control = glmerControl(optimizer = "bobyqa"))
tab_model(apim_brain_behav)
summary(apim_brain_behav)
