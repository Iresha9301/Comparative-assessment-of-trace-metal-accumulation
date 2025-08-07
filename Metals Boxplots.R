
library(Matrix)
library(ggplot2)
library(gridExtra)
library(lattice)
library(plyr)
library(Rmisc)
library(patchwork)
library(dplyr)
library(reshape2)
library(corrplot)
library(Hmisc)
library(RColorBrewer)
library(viridis)


###### Boxplots of metal concentrations between Mangrove and Salt Marsh ######

dat <- read.csv("C:/Users/s5320637/OneDrive - Griffith University/3rd Paper/Data_manuscript.csv")
dat <- dat %>% mutate_if(is.character, as.factor)


ScPlot <- ggplot(dat, aes(x = Wet_type, y = Sc, fill = Site)) +
  geom_boxplot() +
  labs(x = "", y = "Sc (mg/Kg)", fill = "Site") +
  theme_bw() +
  theme(legend.position = "none") +
  scale_fill_viridis_d(option = "viridis") 
ScPlot

VPlot <- ggplot(dat, aes(x = Wet_type, y = V, fill = Site)) +
  geom_boxplot() +
  labs(x = "", y = "V (mg/Kg)", fill = "Site") +
  theme_bw() +
  theme(legend.position = "none") +
  scale_fill_viridis_d(option = "viridis") 
VPlot


CrPlot <- ggplot(dat, aes(x = Wet_type, y = Cr, fill = Site)) +
  geom_boxplot() +
  labs(x = "", y = "Cr (mg/Kg)", fill = "Site") +
  theme_bw() +
  theme(legend.position = "none") +
  scale_fill_viridis_d(option = "viridis") 
CrPlot

MnPlot <- ggplot(dat, aes(x = Wet_type, y = Mn, fill = Site)) +
  geom_boxplot() +
  labs(x = "", y = "Mn (%)", fill = "Site") +
  theme_bw() +
  theme(legend.position = "none") +
  scale_fill_viridis_d(option = "viridis") 
MnPlot

FePlot <- ggplot(dat, aes(x = Wet_type, y = Fe, fill = Site)) +
  geom_boxplot() +
  labs(x = "", y = "Fe (%)", fill = "Site") +
  theme_bw() +
  theme(legend.position = "none") +
  scale_fill_viridis_d(option = "viridis") 
FePlot

CoPlot <- ggplot(dat, aes(x = Wet_type, y = Co, fill = Site)) +
  geom_boxplot() +
  labs(x = "", y = "Co (mg/Kg)", fill = "Site") +
  theme_bw() +
  theme(legend.position = "none") +
  scale_fill_viridis_d(option = "viridis") 
CoPlot

NiPlot <- ggplot(dat, aes(x = Wet_type, y = Ni, fill = Site)) +
  geom_boxplot() +
  geom_hline(yintercept = 21, color = "red", linetype = "dashed", size = 1) +  # First horizontal line
  geom_hline(yintercept = 52, color = "red", linetype = "dashed", size = 1) +
  labs(x = "", y = "Ni (mg/Kg)", fill = "Site") +
  theme_bw() +
  theme(legend.position = "none") +
  scale_fill_viridis_d(option = "viridis") 
NiPlot

CuPlot <- ggplot(dat, aes(x = Wet_type, y = Cu, fill = Site)) +
  geom_boxplot() +
  labs(x = "", y = "Cu (mg/Kg)", fill = "Site") +
  theme_bw() +
  theme(legend.position = "none") +
  scale_fill_viridis_d(option = "viridis") 
CuPlot

ZnPlot <- ggplot(dat, aes(x = Wet_type, y = Zn, fill = Site)) +
  geom_boxplot() +
  labs(x = "", y = "Zn (mg/Kg)", fill = "Site") +
  theme_bw() +
  theme(legend.position = "none") +
  scale_fill_viridis_d(option = "viridis") 
ZnPlot

AsPlot <- ggplot(dat, aes(x = Wet_type, y = As, fill = Site)) +
  geom_boxplot() +
  labs(x = "", y = "As (mg/Kg)", fill = "Site") +
  theme_bw() +
  theme(legend.position = "none") +
  scale_fill_viridis_d(option = "viridis") 
AsPlot

SePlot <- ggplot(dat, aes(x = Wet_type, y = Se, fill = Site)) +
  geom_boxplot() +
  labs(x = "", y = "Se (mg/Kg)", fill = "Site") +
  theme_bw() +
  theme(legend.position = "none") +
  scale_fill_viridis_d(option = "viridis") 
SePlot

MoPlot <- ggplot(dat, aes(x = Wet_type, y = Mo, fill = Site)) +
  geom_boxplot() +
  labs(x = "", y = "Mo (mg/Kg)", fill = "Site") +
  theme_bw() +
  theme(legend.position = "none") +
  scale_fill_viridis_d(option = "viridis") 
MoPlot

CdPlot <- ggplot(dat, aes(x = Wet_type, y = Cd, fill = Site)) +
  geom_boxplot() +
  labs(x = "", y = "Cd (mg/Kg)", fill = "Site") +
  theme_bw() +
  theme(legend.position = "none") +
  scale_fill_viridis_d(option = "viridis") 
CdPlot

SnPlot <- ggplot(dat, aes(x = Wet_type, y = Sn, fill = Site)) +
  geom_boxplot() +
  labs(x = "", y = "Sn (mg/Kg)", fill = "Site") +
  theme_bw() +
  theme(legend.position = "none") +
  scale_fill_viridis_d(option = "viridis") 
SnPlot

PbPlot <- ggplot(dat, aes(x = Wet_type, y = Pb, fill = Site)) +
  geom_boxplot() +
  labs(x = "", y = "Pb (mg/Kg)", fill = "Site") +
  theme_bw() +
  theme(legend.position = "none") +
  scale_fill_viridis_d(option = "viridis") 
PbPlot



Figure <- (CrPlot| VPlot| ScPlot | ZnPlot | CuPlot|
             NiPlot | PbPlot | SnPlot| CdPlot| MoPlot| SePlot| AsPlot | CoPlot| FePlot| MnPlot) +
  plot_layout(guides = 'collect', ncol = 3, nrow = 5) 
Figure +theme(legend.position = "none")



Figure <- (CrPlot | VPlot | ScPlot | ZnPlot | CuPlot |
             NiPlot | PbPlot | SnPlot | CdPlot | MoPlot | 
             SePlot | FePlot | CoPlot | AsPlot | MnPlot) +
  plot_layout(guides = 'collect', ncol = 3, nrow = 5) & 
  theme(
    legend.position = "bottom",
    text = element_text(size = 14),   # Increase text size globally
    axis.title = element_text(size = 14),  # Axis titles
    axis.text = element_text(size = 14),   # Axis labels
    plot.title = element_text(size = 18, face = "bold")  # Plot titles
  )  

Figure

Figure <- (CrPlot | VPlot | ScPlot |
             ZnPlot | CuPlot | NiPlot |
             PbPlot | SnPlot | CdPlot |
             MoPlot | SePlot | FePlot |
             CoPlot | AsPlot | MnPlot) +
  plot_layout(
    guides = 'collect',
    ncol = 3,
    nrow = 5,
    heights = unit(rep(2.6, 5), "null")  # Increase each row height
  ) &
  theme(
    legend.position = "bottom",
    text = element_text(size = 14),
    axis.title = element_text(size = 14),
    axis.text = element_text(size = 14),
    plot.title = element_text(size = 18, face = "bold")
  )

Figure





###### Physio chemical parameters #####


pHPlot <- ggplot(dat, aes(x = Wet_type, y = pH, fill = Site)) +
  geom_boxplot() +
  labs(x = "", y = "pH", fill = "Site") +
  theme_bw() +
  theme(legend.position = "none") +
  scale_fill_viridis_d(option = "viridis") 
pHPlot

ECPlot <- ggplot(dat, aes(x = Wet_type, y = EC, fill = Site)) +
  geom_boxplot() +
  labs(x = "", y = "EC (mS/cm)", fill = "Site") +
  theme_bw() +
  theme(legend.position = "none") +
  scale_fill_viridis_d(option = "viridis") 
ECPlot

TNPlot <- ggplot(dat, aes(x = Wet_type, y = TN, fill = Site)) +
  geom_boxplot() +
  labs(x = "", y = "TN (%)", fill = "Site") +
  theme_bw() +
  theme(legend.position = "none") +
  scale_fill_viridis_d(option = "viridis") 
TNPlot

TOCPlot <- ggplot(dat, aes(x = Wet_type, y = TOC, fill = Site)) +
  geom_boxplot() +
  labs(x = "", y = "TOC (%)", fill = "Site") +
  theme_bw() +
  theme(legend.position = "none") +
  scale_fill_viridis_d(option = "viridis") 
TOCPlot

AVSPlot <- ggplot(dat, aes(x = Wet_type, y = AVS, fill = Site)) +
  geom_boxplot() +
  labs(x = "", y = "AVS (µmol/g)", fill = "Site") +
  theme_bw() +
  theme(legend.position = "none") +
  scale_fill_viridis_d(option = "viridis") 
AVSPlot

ClayPlot <- ggplot(dat, aes(x = Wet_type, y = Clay, fill = Site)) +
  geom_boxplot() +
  labs(x = "", y = "Clay (%)", fill = "Site") +
  theme_bw() +
  theme(legend.position = "none") +
  scale_fill_viridis_d(option = "viridis") 
ClayPlot

SiltPlot <- ggplot(dat, aes(x = Wet_type, y = Silt, fill = Site)) +
  geom_boxplot() +
  labs(x = "", y = "Silt (%)", fill = "Site") +
  theme_bw() +
  theme(legend.position = "none") +
  scale_fill_viridis_d(option = "viridis") 
SiltPlot

SandPlot <- ggplot(dat, aes(x = Wet_type, y = Sand, fill = Site)) +
  geom_boxplot() +
  labs(x = "", y = "Sand (%)", fill = "Site") +
  theme_bw() +
  theme(legend.position = "none") +
  scale_fill_viridis_d(option = "viridis") 
SandPlot


Figure <- (pHPlot| ECPlot| TNPlot| TOCPlot| AVSPlot|ClayPlot| SiltPlot| SandPlot) +
  plot_layout(guides = 'collect', ncol = 3, nrow = 3) 
Figure + theme(legend.position = "right")
               
    
Figure <- (pHPlot| ECPlot| TNPlot| TOCPlot| AVSPlot|ClayPlot| SiltPlot| SandPlot) +
  plot_layout(guides = 'collect', ncol = 3, nrow = 3, 
              heights = unit(rep(2.6, 5), "null"))  # Increase each row height & 
  theme(
    legend.position = "bottom", 
    text = element_text(size = 14),   # Increase text size globally
    axis.title = element_text(size = 14),  # Axis titles
    axis.text = element_text(size = 14),   # Axis labels
    plot.title = element_text(size = 18, face = "bold")  # Plot titles
  )  

Figure              

               



