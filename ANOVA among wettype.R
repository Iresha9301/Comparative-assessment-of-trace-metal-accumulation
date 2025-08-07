
library(ggplot2)
library(ggsignif)
library(dplyr)
library(lme4)
library(lmerTest)
library(ggplot2)
library(ggeffects)
library(MuMIn)


dat <- read.csv("C:/Users/s5320637/OneDrive - Griffith University/3rd Paper/Data_manuscriptlog.csv")
dat <- dat %>% mutate_if(is.character, as.factor)


## Sc ##

qqnorm(dat$Sc, main = "Q-Q Plot")
qqline(dat$Sc, col = "red")

# Shapiro-Wilk Test
shapiro_test <- shapiro.test(dat$Sc)
print(shapiro_test)
#Shapiro-Wilk normality test
#data:  Mdat$Sc
#W = 0.91279, p-value = 0.09635

# Perform Two-Way ANOVA
Scanova_result <- aov(dat$Sc ~ Site * Wet_type, data = dat)
summary(Scanova_result)
#         Df  Sum Sq  Mean Sq F value  Pr(>F)    
#Site           2 0.03240 0.016198  26.187 4.2e-05 ***
#  Wet_type       1 0.00665 0.006652  10.754 0.00659 ** 
#  Site:Wet_type  2 0.00845 0.004224   6.829 0.01047 *  
#  Residuals     12 0.00742 0.000619                    
#---
# Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1


## V ##

qqnorm(dat$V, main = "Q-Q Plot")
qqline(dat$V, col = "red")

# Shapiro-Wilk Test
shapiro_test <- shapiro.test(dat$V)
print(shapiro_test)
#Shapiro-Wilk normality test
#data:  Mdat$V
#W = 0.77497, p-value = 0.0006873


# Perform Two-Way ANOVA
Vanova_result <- aov(dat$V ~ Site * Wet_type, data = dat)
summary(Vanova_result)
#             Df Sum Sq Mean Sq F value Pr(>F)  
#Site           2 0.2381 0.11905   3.364 0.0692 .
#Wet_type       1 0.2933 0.29328   8.287 0.0139 *
 # Site:Wet_type  2 0.3812 0.19061   5.386 0.0214 *
 # Residuals     12 0.4247 0.03539                     
#---
# Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1


## Cr ##

qqnorm(dat$Cr, main = "Q-Q Plot")
qqline(dat$Cr, col = "red")

# Shapiro-Wilk Test
shapiro_test <- shapiro.test(dat$Cr)
print(shapiro_test)
#Shapiro-Wilk normality test
#data:  Mdat$Cr
#W = 0.82122, p-value = 0.003078


# Perform Two-Way ANOVA
Cranova_result <- aov(dat$Cr ~ Site * Wet_type, data = dat)
summary(Cranova_result)

#             Df Sum Sq Mean Sq F value   Pr(>F)    
#Site           2 0.3925 0.19625   17.58 0.000271 ***
#  Wet_type       1 0.3031 0.30314   27.16 0.000218 ***
 # Site:Wet_type  2 0.3637 0.18183   16.29 0.000380 ***
#  Residuals     12 0.1339 0.01116                    
#---
#  Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1


## Mn ##

qqnorm(dat$Mn, main = "Q-Q Plot")
qqline(dat$Mn, col = "red")

# Shapiro-Wilk Test
shapiro_test <- shapiro.test(dat$Mn)
print(shapiro_test)
#Shapiro-Wilk normality test
#data:  Mdat$Mn
#W = 0.90831, p-value = 0.08032


# Perform Two-Way ANOVA
Mnanova_result <- aov(dat$Mn ~ Site * Wet_type, data = dat)
summary(Mnanova_result)

#             Df Sum Sq Mean Sq F value   Pr(>F)    
#Site           2 2.1020  1.0510   23.23 7.49e-05 ***
#  Wet_type       1 1.2710  1.2710   28.09 0.000188 ***
#  Site:Wet_type  2 2.0133  1.0067   22.25 9.19e-05 ***
#  Residuals     12 0.5431  0.0453
#  Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

## Fe ##

qqnorm(dat$Fe, main = "Q-Q Plot")
qqline(dat$Fe, col = "red")

# Shapiro-Wilk Test
shapiro_test <- shapiro.test(dat$Fe)
print(shapiro_test)
#Shapiro-Wilk normality test
#data:  Mdat$Fe
#W = 0.84992, p-value = 0.008443

# Perform Two-Way ANOVA
Feanova_result <- aov(dat$Fe ~ Site * Wet_type, data = dat)
summary(Feanova_result)
#         Df Sum Sq Mean Sq F value  Pr(>F)   
#Site           2 0.7899  0.3950   9.034 0.00404 **
#  Wet_type       1 0.6609  0.6609  15.117 0.00216 **
#  Site:Wet_type  2 0.8387  0.4193   9.591 0.00325 **
#  Residuals     12 0.5246  0.0437                     
#---
#  Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1




## Co ##

qqnorm(dat$Co, main = "Q-Q Plot")
qqline(dat$Co, col = "red")

# Shapiro-Wilk Test
shapiro_test <- shapiro.test(dat$Co)
print(shapiro_test)
#Shapiro-Wilk normality test
#data:  Mdat$Co
#W = 0.95111, p-value = 0.4426

# Perform Two-Way ANOVA
Coanova_result <- aov(dat$Co ~ Site * Wet_type, data = dat)
summary(Coanova_result)

#Df Sum Sq Mean Sq F value   Pr(>F)    
#Site           2 0.8710  0.4355   34.10 1.12e-05 ***
 # Wet_type       1 0.2483  0.2483   19.44 0.000851 ***
 # Site:Wet_type  2 0.5330  0.2665   20.87 0.000124 ***
#  Residuals     12 0.1532  0.0128               
#---
#  Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1




## Cu ##

qqnorm(dat$Cu, main = "Q-Q Plot")
qqline(dat$Cu, col = "red")

# Shapiro-Wilk Test
shapiro_test <- shapiro.test(dat$Cu)
print(shapiro_test)
#Shapiro-Wilk normality test
#data:  Mdat$Cu
#W = 0.92172, p-value = 0.1387

# Perform Two-Way ANOVA
Cuanova_result <- aov(dat$Cu ~ Site * Wet_type, data = dat)
summary(Cuanova_result)
#           Df  Sum Sq Mean Sq F value Pr(>F)  
#Site           2 0.02187 0.01093   0.418 0.6677  
#Wet_type       1 0.13261 0.13261   5.068 0.0439 *
#  Site:Wet_type  2 0.03712 0.01856   0.709 0.5115  
#Residuals     12 0.31399 0.02617                 
#---
#  Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

## Ni ##

qqnorm(dat$Ni, main = "Q-Q Plot")
qqline(dat$Ni, col = "red")

# Shapiro-Wilk Test
shapiro_test <- shapiro.test(dat$Ni)
print(shapiro_test)
#Shapiro-Wilk normality test
#data:  Mdat$Ni
#W = 0.85128, p-value = 0.008873



# Perform Two-Way ANOVA
Nianova_result <- aov(dat$Ni ~ Site * Wet_type, data = dat)
summary(Nianova_result)

#              Df  Sum Sq Mean Sq F value Pr(>F)  
#Site           2 0.17308 0.08654   3.729 0.0550 .
#Wet_type       1 0.10347 0.10347   4.458 0.0564 .
#Site:Wet_type  2 0.06335 0.03167   1.365 0.2924  
#Residuals     12 0.27851 0.02321                 
#---
#  Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1



## As ##

qqnorm(dat$As, main = "Q-Q Plot")
qqline(dat$As, col = "red")

# Shapiro-Wilk Test
shapiro_test <- shapiro.test(dat$As)
print(shapiro_test)
#Shapiro-Wilk normality test
#data:  Mdat$As
#W = 0.91707, p-value = 0.1147


# Perform Two-Way ANOVA
Asanova_result <- aov(dat$As ~ Site * Wet_type, data = dat)
summary(Asanova_result)
#       Df Sum Sq Mean Sq F value  Pr(>F)   
#Site           2 0.0769  0.0384   1.324 0.30234   
#Wet_type       1 0.3641  0.3641  12.543 0.00406 **
#  Site:Wet_type  2 0.2275  0.1137   3.918 0.04902 * 
#  Residuals     12 0.3484  0.0290                   
                  
#---
#  Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1


## Se ##

qqnorm(dat$Se, main = "Q-Q Plot")
qqline(dat$Se, col = "red")

# Shapiro-Wilk Test
shapiro_test <- shapiro.test(dat$Se)
print(shapiro_test)
#Shapiro-Wilk normality test
#data:  Mdat$As
#W = 0.93968, p-value = 0.2861


# Perform Two-Way ANOVA
Seanova_result <- aov(dat$Se ~ Site * Wet_type, data = dat)
summary(Seanova_result)
#   Df  Sum Sq Mean Sq F value   Pr(>F)    
#Site           2 0.27092 0.13546   21.33 0.000112 ***
#  Wet_type       1 0.12264 0.12264   19.31 0.000874 ***
#  Site:Wet_type  2 0.17466 0.08733   13.75 0.000786 ***
#  Residuals     12 0.07622 0.00635                      
#---
#  Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1




## Mo ##

qqnorm(dat$Mo, main = "Q-Q Plot")
qqline(dat$Mo, col = "red")

# Shapiro-Wilk Test
shapiro_test <- shapiro.test(dat$Mo)
print(shapiro_test)
#Shapiro-Wilk normality test
#data:  Mdat$Mo
#W = 0.92161, p-value = 0.138


# Perform Two-Way ANOVA
Moanova_result <- aov(dat$Mo ~ Site * Wet_type, data = dat)
summary(Moanova_result)
#               Df  Sum Sq  Mean Sq F value Pr(>F)  
#Site           2 0.06234 0.031170   6.141 0.0146 *
#  Wet_type       1 0.00046 0.000460   0.091 0.7685  
#Site:Wet_type  2 0.01892 0.009458   1.864 0.1973  
#Residuals     12 0.06090 0.005075                
#---
#  Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1




## Cd ##

qqnorm(dat$Cd, main = "Q-Q Plot")
qqline(dat$Cd, col = "red")

# Shapiro-Wilk Test
shapiro_test <- shapiro.test(dat$Cd)
print(shapiro_test)
#Shapiro-Wilk normality test
#data:  Mdat$As
#W =0.76227, p-value = 0.0004668


Cdanova_result <- aov(Cd ~ Site * Wet_type, data = dat)
summary(Cdanova_result)
#Df    Sum Sq   Mean Sq F value Pr(>F)
#Site           2 8.100e-06 4.049e-06   0.398  0.680
#Wet_type       1 9.800e-07 9.770e-07   0.096  0.762
#Site:Wet_type  2 8.180e-06 4.089e-06   0.402  0.677
#Residuals     12 1.219e-04 1.016e-05   



## Sn ##

qqnorm(dat$Sn, main = "Q-Q Plot")
qqline(dat$Sn, col = "red")

# Shapiro-Wilk Test
shapiro_test <- shapiro.test(dat$Sn)
print(shapiro_test)
#Shapiro-Wilk normality test
#data:  Mdat$As
#W = 0.92359, p-value = 0.1497


# Perform Two-Way ANOVA
Snanova_result <- aov(dat$Sn ~ Site * Wet_type, data = dat)
summary(Snanova_result)
#               Df   Sum Sq  Mean Sq F value  Pr(>F)   
#Site           2 0.002311 0.001155   2.142 0.16019   
#Wet_type       1 0.005637 0.005637  10.449 0.00719 **
#  Site:Wet_type  2 0.000778 0.000389   0.721 0.50616   
#Residuals     12 0.006474 0.000539                                      
#---
#  Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1



## Pb ##

qqnorm(dat$Pb, main = "Q-Q Plot")
qqline(dat$Pb, col = "red")

# Shapiro-Wilk Test
shapiro_test <- shapiro.test(dat$Pb)
print(shapiro_test)
#Shapiro-Wilk normality test
#data:  Mdat$As
#W = 0.82392, p-value = 0.003375

# Perform Two-Way ANOVA
Pbanova_result <- aov(dat$Pb ~ Site * Wet_type, data = dat)
summary(Pbanova_result)

#             Df Sum Sq Mean Sq F value   Pr(>F)    
#Site           2 0.0091  0.0045   0.251 0.782124    
#Wet_type       1 0.3754  0.3754  20.747 0.000661 ***
#  Site:Wet_type  2 0.4543  0.2271  12.553 0.001144 ** 
#  Residuals     12 0.2171  0.0181                     
#---
#  Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

## Zn ##

qqnorm(dat$Zn, main = "Q-Q Plot")
qqline(dat$An, col = "red")

# Shapiro-Wilk Test
shapiro_test <- shapiro.test(dat$Zn)
print(shapiro_test)
#Shapiro-Wilk normality test
#data:  Mdat$Mg
#W = 0.7818, p-value = 0.0008499


# Perform Two-Way ANOVA
Znanova_result <- aov(dat$Zn ~ Site * Wet_type, data = dat)
summary(Znanova_result)

#              Df Sum Sq Mean Sq F value Pr(>F)  
#Site           2 0.2115 0.10574   4.680 0.0314 *
#  Wet_type       1 0.2011 0.20107   8.900 0.0114 *
#  Site:Wet_type  2 0.2058 0.10289   4.554 0.0338 *
#  Residuals     12 0.2711 0.02259                 
#---
#  Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1




### Physiochemical parameters ###



## TN ##

qqnorm(dat$TN, main = "Q-Q Plot")
qqline(dat$TN, col = "red")

# Shapiro-Wilk Test
shapiro_test <- shapiro.test(dat$TN)
print(shapiro_test)
#Shapiro-Wilk normality test
#data:  Mdat$As
#W = 0.92768, p-value = 0.1767


# Perform Two-Way ANOVA
TNanova_result <- aov(dat$TN ~ Site * Wet_type, data = dat)
summary(TNanova_result)
#  Df   Sum Sq  Mean Sq F value   Pr(>F)    
#Site           2 0.001500 0.000750   1.056  0.37813    
#Wet_type       1 0.024429 0.024429  34.400 7.66e-05 ***
#  Site:Wet_type  2 0.011848 0.005924   8.342  0.00536 ** 
 # Residuals     12 0.008522 0.000710                     
#---
#  Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1



## TOC ##

qqnorm(dat$TOC, main = "Q-Q Plot")
qqline(dat$TOC, col = "red")

# Shapiro-Wilk Test
shapiro_test <- shapiro.test(dat$TOC)
print(shapiro_test)
#Shapiro-Wilk normality test
#data:  Mdat$As
#W = 0.90314, p-value = 0.06518


# Perform Two-Way ANOVA
TOCanova_result <- aov(dat$TOC ~ Site * Wet_type, data = dat)
summary(TOCanova_result)
#  Df Sum Sq Mean Sq F value   Pr(>F)    
#Site           2 0.1438  0.0719   7.219 0.008746 ** 
#  Wet_type       1 0.5684  0.5684  57.086 6.72e-06 ***
#  Site:Wet_type  2 0.2648  0.1324  13.294 0.000904 ***
#  Residuals     12 0.1195  0.0100                     
#---
#  Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1




## AVS ##

qqnorm(dat$AVS, main = "Q-Q Plot")
qqline(dat$AVS, col = "red")

# Shapiro-Wilk Test
shapiro_test <- shapiro.test(dat$AVS)
print(shapiro_test)
#Shapiro-Wilk normality test
#data:  Mdat$As
#W = 0.93496, p-value = 0.2371

# Perform Two-Way ANOVA
AVSanova_result <- aov(dat$AVS ~ Site * Wet_type, data = dat)
summary(AVSanova_result)
#              Df  Sum Sq  Mean Sq F value  Pr(>F)   
#Site           2 0.03667 0.018337  12.790 0.00106 **
#  Wet_type       1 0.01652 0.016516  11.519 0.00533 **
#  Site:Wet_type  2 0.00461 0.002307   1.609 0.24038   
#Residuals     12 0.01720 0.001434                 
#---
#  Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
 




## pH ##

qqnorm(dat$pH, main = "Q-Q Plot")
qqline(dat$pH, col = "red")

# Shapiro-Wilk Test
shapiro_test <- shapiro.test(dat$pH)
print(shapiro_test)
#Shapiro-Wilk normality test
#data:  Mdat$As
#W = 0.9435, p-value = 0.3322


# Perform Two-Way ANOVA
pHanova_result <- aov(dat$pH ~ Site * Wet_type, data = dat)
summary(pHanova_result)
#             Df    Sum Sq   Mean Sq F value Pr(>F)  
#Site           2 2.070e-04 1.035e-04   4.062 0.0450 *
#  Wet_type       1 2.207e-04 2.207e-04   8.660 0.0123 *
#  Site:Wet_type  2 4.864e-05 2.432e-05   0.954 0.4124  
#Residuals     12 3.058e-04 2.548e-05                 
#---
#  Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1



## EC ##

qqnorm(dat$EC, main = "Q-Q Plot")
qqline(dat$EC, col = "red")

# Shapiro-Wilk Test
shapiro_test <- shapiro.test(dat$EC)
print(shapiro_test)
#Shapiro-Wilk normality test
#data:  Mdat$As
#W = 0.86924, p-value = 0.01729



# Perform Two-Way ANOVA
ECanova_result <- aov(dat$EC ~ Site * Wet_type, data = dat)
summary(ECanova_result)
#              Df  Sum Sq Mean Sq F value  Pr(>F)   
#Site           2 0.06296 0.03148   6.663 0.01131 * 
#  Wet_type       1 0.06659 0.06659  14.095 0.00275 **
#  Site:Wet_type  2 0.01086 0.00543   1.149 0.34955   
#Residuals     12 0.05670 0.00472
#  Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1



## Clay ##

qqnorm(dat$Clay, main = "Q-Q Plot")
qqline(dat$Clay, col = "red")

# Shapiro-Wilk Test
shapiro_test <- shapiro.test(dat$Clay)
print(shapiro_test)
#Shapiro-Wilk normality test
#data:  Mdat$As
#W = 0.8938, p-value = 0.04486


# Perform Two-Way ANOVA
Clayanova_result <- aov(dat$Clay ~ Site * Wet_type, data = dat)
summary(Clayanova_result)

#Df Sum Sq Mean Sq F value   Pr(>F)    
#Site           2 0.0313  0.0157   19.97 0.000152 ***
#  Wet_type       1 0.3963  0.3963  505.01 3.56e-11 ***
#  Site:Wet_type  2 0.0435  0.0217   27.70 3.19e-05 ***
#  Residuals     12 0.0094  0.0008                     
#---
#  Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1


## Silt ##

qqnorm(dat$Silt, main = "Q-Q Plot")
qqline(dat$Silt, col = "red")

# Shapiro-Wilk Test
shapiro_test <- shapiro.test(dat$Silt)
print(shapiro_test)
#Shapiro-Wilk normality test
#data:  Mdat$As
#W = 0.97262, p-value = 0.8452


# Perform Two-Way ANOVA
Siltanova_result <- aov(dat$Silt ~ Site * Wet_type, data = dat)
summary(Siltanova_result)

#Df  Sum Sq Mean Sq F value   Pr(>F)    
#Site           2 0.15017 0.07508  14.810 0.000575 ***
#  Wet_type       1 0.00000 0.00000   0.000 0.989420    
#Site:Wet_type  2 0.05379 0.02689   5.305 0.022353 *  
#  Residuals     12 0.06084 0.00507                     
#---
#  Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1


## Sand ##

qqnorm(dat$Sand, main = "Q-Q Plot")
qqline(dat$Sand, col = "red")

# Shapiro-Wilk Test
shapiro_test <- shapiro.test(dat$Sand)
print(shapiro_test)
#Shapiro-Wilk normality test
#data:  Mdat$As
#W = 0.9353, p-value = 0.2405

# Perform Two-Way ANOVA
Sandanova_result <- aov(dat$Sand ~ Site * Wet_type, data = dat)
summary(Sandanova_result)
#Df Sum Sq Mean Sq F value   Pr(>F)    
#Site           2 0.0444  0.0222   22.07 9.54e-05 ***
#  Wet_type       1 0.3639  0.3639  361.71 2.51e-10 ***
#  Site:Wet_type  2 0.1036  0.0518   51.50 1.29e-06 ***
#  Residuals     12 0.0121  0.0010                     
#---
#  Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1



