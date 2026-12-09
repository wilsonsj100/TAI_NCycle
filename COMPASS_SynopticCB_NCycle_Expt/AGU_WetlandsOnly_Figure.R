#packages
library(ggplot2)
library(data.table)
library(tidyr)
library(dplyr)
library(ggpubr)
library(car)
library(here)


#read in the data 
dat <- read.csv("COMPASS_SynopticCB_NCycle_Expt/NExpt_All_Data.csv")
head(dat)

dat_WC <- dat %>%
  filter(Zone == "WC")

dat_WC <- dat_WC %>%
  filter(!Site == "MSM")

dat_WC <- dat_WC %>%
  mutate(Site = factor(Site, levels=c("Gcrew", "GWI","SWH")))

levels(dat_WC$Site)

#summarize by site
RatesAvg <- dat_WC %>% 
  group_by(Site) %>% 
  dplyr::summarize(mean = as.numeric(mean(DNF_Rate_g_hr, na.rm=TRUE)),
                   std = sd(DNF_Rate_g_hr, na.rm=TRUE), 
                   se = as.numeric(std/(sqrt(3))))
RatesAvg <- as.data.frame(RatesAvg)
head(RatesAvg)

RatesAvg <- RatesAvg %>%
  mutate(Site = factor(Site, levels=c("SWH", "Gcrew", "GWI")))


#set colors
compass_coolors2 <- c("deeppink4", "#8B004F", "#5C0035")


Allavg <- ggplot(data=RatesAvg, aes(x=Site, y=mean, fill=Site)) +
  geom_bar(stat="identity", color="black")+
  labs(y=expression("DNF: nmoles N"[2]*"-N wet g"^-1*" h"^-1)) +
  xlab(" ") + 
  ylim(0,20)+
  #ggtitle("Denitrification Rates") +
  #geom_text(aes(label = cld, y = cldy), vjust = -0.5) +
  #annotate("text", x=1.2, y=25, label= "Zone: p-value = 0.02") +
  theme_classic() +
  scale_fill_manual(values=compass_coolors2) +
  scale_x_discrete(labels=c("Oligohaline", "Mesohaline", "Polyhaline")) +
  theme(panel.background = element_rect(colour = "white", size=1.2), 
        legend.position = "NONE", 
        legend.title= element_blank(), 
        axis.text=element_text(size=12), 
        axis.title=element_text(size=12)) + 
  geom_errorbar(aes(ymin=mean-se, ymax=mean+se), width=.05, size=1,
                position=position_dodge(.9))
Allavg


