library(dplyr)
library(ggplot2)
library(ggsignif)
library(lme4)
library(lmerTest)
library(ggplot2)
library(ggeffects)
library(MuMIn)
library(tidyr)


#########Igeo############

dat <- read.csv("C:/Users/s5320637/OneDrive - Griffith University/3rd Paper/Igeo.csv")
dat <- dat %>% mutate_if(is.character, as.factor)
head(dat)

dat <- dat %>%
  mutate(across(Sc:Pb, ~ as.numeric(as.character(.))))

long_data <- dat %>%
  pivot_longer(cols = Sc:Pb, names_to = "Metal", values_to = "Igeo")



ggplot(long_data, aes(x = Metal, y = Igeo, fill = Site)) +
  stat_summary(
    fun = mean,
    geom = "col",
    position = position_dodge(width = 0.8)
  ) +
  stat_summary(
    fun.data = mean_se,
    geom = "errorbar",
    position = position_dodge(width = 0.8),
    width = 0.4
  ) +
  geom_hline(yintercept = c(1, 2, 3, 4), color = "black", linetype = "dashed", size = 0.6) +
  facet_wrap(~ Wet_type) +
  labs(
    title = "",
    x = "Metal",
    y = "Igeo"
  ) +
  scale_fill_manual(
    values = c("Jacobs Well" = "purple4", "Logan" = "green4", "Tingalpa" = "yellow3") # Add colors for your sites
  ) +
  theme_test() +
  theme(legend.position = "bottom")


###### Contamination Factor########


dat <- read.csv("C:/Users/s5320637/OneDrive - Griffith University/3rd Paper/CF.csv")
dat <- dat %>% mutate_if(is.character, as.factor)


# Reshape data
long_data <- dat %>%
  pivot_longer(cols = Sc:Pb, names_to = "Metal", values_to = "CF")


ggplot(long_data, aes(x = Metal, y = CF, fill = Site)) +
  stat_summary(
    fun = mean,
    geom = "col",
    position = position_dodge(width = 0.8)
  ) +
  stat_summary(
    fun.data = mean_se,
    geom = "errorbar",
    position = position_dodge(width = 0.8),
    width = 0.4
  ) +
  geom_hline(yintercept = c(1, 3, 6), color = "black", linetype = "dashed", size = 0.6) +
  facet_wrap(~ Wet_type) +
  labs(
    title = "",
    x = "Metal",
    y = "CF"
  ) +
  scale_fill_manual(
    values = c("Jacobs Well" = "purple4", "Logan" = "green4", "Tingalpa" = "yellow3") # Add colors for your sites
  ) +
  theme_test() +
  theme(legend.position = "bottom")





######PERI for Site##########


Mdat <- dat %>% filter(Wet_type == "Mangrove")

Figure_Mg <- ggplot(Mdat, aes(x = Wet_type, y = PERI, fill = Site)) +
  geom_boxplot(position = position_dodge(width = 0.8)) +
  scale_fill_manual(values = c("Logan" = "purple4", "Jacobs Well" = "green4", "Tingalpa" = "yellow3")) +
  geom_hline(yintercept = c(30, 100), color = "black", linetype = "dashed", size = 0.8) +
  labs(
    title = "",
    x = "",
    y = "",
    fill = ""
  ) +
  theme_test()+
  theme(legend.position = "none", 
        text = element_text(size = 14),   # Increase text size globally
    axis.title = element_text(size = 16),  # Axis titles
    axis.text = element_text(size = 14),   # Axis labels
    plot.title = element_text(size = 18, face = "bold")  # Plot titles
  )  

Figure_Mg



Mdat <- dat %>% filter(Wet_type == "Salt Marsh")


Figure_Sm <- ggplot(Mdat, aes(x = Wet_type, y = PERI, fill = Site)) +
  geom_boxplot(position = position_dodge(width = 0.8)) +
  scale_fill_manual(values = c("Logan" = "purple4", "Jacobs Well" = "green4", "Tingalpa" = "yellow3")) +
  geom_hline(yintercept = c(30, 100), color = "black", linetype = "dashed", size = 0.6) +
  labs(
    title = "",
    x = "",
    y = "",
    fill = ""
  ) +
  theme_test()+
  theme(legend.position = "none", 
        text = element_text(size = 14),   # Increase text size globally
        axis.title = element_text(size = 16),  # Axis titles
        axis.text = element_text(size = 14),   # Axis labels
        plot.title = element_text(size = 18, face = "bold")  # Plot titles
  )  

Figure_Sm


########PERI for each Metal#########


dat <- read.csv("C:/Users/s5320637/OneDrive - Griffith University/3rd Paper/PERI.csv")
dat <- dat %>% mutate_if(is.character, as.factor)

# Reshape data
long_data <- dat %>%
  pivot_longer(cols = Sc:Pb, names_to = "Metal", values_to = "PERI")



ggplot(long_data, aes(x = Metal, y = PERI, fill = Site)) +
  stat_summary(
    fun = mean,
    geom = "col",
    position = position_dodge(width = 0.8)
  ) +
  stat_summary(
    fun.data = mean_se,
    geom = "errorbar",
    position = position_dodge(width = 0.8),
    width = 0.4
  ) +
  facet_wrap(~ Wet_type) +
  labs(
    title = "",
    x = "Metal",
    y = "PERI"
  ) +
  scale_fill_manual(
    values = c("Jacobs Well" = "purple4", "Logan" = "green4", "Tingalpa" = "yellow3") # Add colors for your sites
  ) +
  theme_test() +
  theme(legend.position = "bottom")



