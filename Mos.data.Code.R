rm(list=ls())

library(readr)
library(dplyr)
library(ggplot2)
library(gmodels)
library(glmmTMB)

lighttrap_coll <- read_csv("C:path/Light trap.csv")

#Checking for effect of animal presence near or inside structure of collection and use of deterrents (fire burning indoors, mosquito coil, spray) inside structure of mosquito collection
mosq.model <- glmmTMB(an_funestus_f ~ Allocation.y*Animal + (1|structure_id.y), family = "nbinom2", data = lighttrap_coll[which(lighttrap_coll$Month_Yr == "2023-03"),])
mosq.model <- glmmTMB(an_funestus_f ~ Allocation.y*Deterrence + (1|structure_id.y), family = "nbinom2", zi=~1, data = lighttrap_coll[which(lighttrap_coll$Month_Yr == "2023-03"),])

emmip(mosq.model, Deterrence ~ Allocation.y)
emmip(mosq.model, Animal ~ Allocation.y)
emmeans(mosq.model, pairwise ~ Deterrence|Allocation.y)
emmeans(mosq.model, pairwise ~ Animal|Allocation.y)
contrast(emmeans(mosq.model, pairwise ~ Deterrence|Allocation.y), "consec", simple = "each", combine = TRUE, adjust = "mvt")
interactions:: cat_plot(mosq.model, pred = Allocation.y, modx = Deterrence, geom = c("line"), plot.points = TRUE)
contrast(emmeans(mosq.model, pairwise ~ Animal|Allocation.y), "consec", simple = "each", combine = TRUE, adjust = "mvt")
interactions:: cat_plot(mosq.model, pred = Allocation.y, modx = Animal, geom = c("line"), plot.points = TRUE)

#Baseline
mosq.model1 <- glmmTMB(an_funestus_f ~ Allocation.y + (1|structure_id.y), family = "nbinom2", data = lighttrap_coll[which(lighttrap_coll$Month_Yr == "2023-03"),])
summary(mosq.model1)
regrid(emmeans(mosq.model1, pairwise ~ Allocation.y))
cbind(Estimate = coef(mosq.model1), exp(confint(mosq.model1)))


#Post modification
mosq.model1 <- glmmTMB(an_funestus_f ~ Allocation.y + (1|structure_id.y), family = "nbinom2", data = lighttrap_coll[which(lighttrap_coll$Month_Yr != "2023-03"),])
summary(mosq.model1)
regrid(emmeans(mosq.model1, pairwise ~ Allocation.y))
cbind(Estimate = coef(mosq.model1), exp(confint(mosq.model1)))

mosq.model1 <- glmmTMB(an_funestus_f ~ House_Screened + (1|structure_id.y), family = "nbinom2", data = lighttrap_coll[which(lighttrap_coll$Month_Yr != "2023-03"),])
summary(mosq.model1)
regrid(emmeans(mosq.model1, pairwise ~ House_Screened))
cbind(Estimate = coef(mosq.model1), exp(confint(mosq.model1)))

Plot_fun <- lighttrap_coll[which(lighttrap_coll$Month_Yr != "2023-03"),] %>% group_by(Allocation.y) %>% summarise(mean = ci(an_funestus_f, na.rm=T)[1], lowCI = ci(an_funestus_f, na.rm=T)[2], hiCI = ci(an_funestus_f, na.rm=T)[3], sd = ci (an_funestus_f, na.rm=T)[4])
Plot_fun$Species <- "An. funestus"
Plot_cul <- lighttrap_coll[which(lighttrap_coll$Month_Yr != "2023-03"),] %>% group_by(Allocation.y) %>% summarise(mean = ci(culex_f, na.rm=T)[1], lowCI = ci(culex_f, na.rm=T)[2], hiCI = ci(culex_f, na.rm=T)[3], sd = ci (culex_f, na.rm=T)[4])
Plot_cul$Species <- "culex spp."
Plot_data <- rbind(Plot_fun,Plot_cul)

ggplot(Plot_data, aes(x=Species, y=mean, fill=Allocation.y)) + 
  geom_bar(stat="identity", color="black", 
           position=position_dodge(), width = 0.5) +
  geom_errorbar(aes(ymin=mean-sd, ymax=mean+sd), width=.2,
                position=position_dodge(0.5)) +
  scale_y_continuous(expand = c(0,0)) +
  labs(y = "Mean density")+
  theme_classic() +
  scale_fill_grey(start = 0.2, end = .9) +
  theme(axis.title.x = element_blank(), axis.text.x = element_text(face = "italic")) +
  guides(fill=guide_legend(title="Arm"))

