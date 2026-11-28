# Smith, W. (2026). Statistical analysis of oviposition and feeding experiments. GitHub. https://github.com/barilliumcode/frosted/blob/0dd55ac4f52c11364c261fda16fc3b5a5785e6ab/Statistics.R

setwd("~/Desktop/Journal of Insect Conservation Submission/R Code")

#--------------------------------------------------------------------------------

# Packages used
install.packages("ggplot2") #graphing
install.packages("ggpubr") #graphing
install.packages("car") #levene's test
install.packages("epitools") #odds ratio
install.packages("dplyr") #laydf bar graph order
install.packages("tidyr") #for reshaping laydata to wide format
library(ggplot2)
library(ggpubr)
library(car)
library(epitools)
library(dplyr)
library(tidyr)

#--------------------------------------------------------------------------------
# Does the chance of survival differ between feeding groups?

surv<-read.csv("Statistics_survival.csv")

# Finding the percent survival 
survivalTable<-table(surv$Pupation, surv$Treatment)
survivalTable
# Total number of egg hatch = 296
71+103+74+48
# Hatches in sundial feeding group = 145
# Hatches in large leaf feeding group = 151
# Pupated in sundial feeding group = 74
# Pupated in large leaf feeding group = 48
74/145 # Sundial pupated percentage: 51.03%
48/151 #Large Leaf pupated percentage: 31.79%
# Odds Ratio = 2.236502, CI = 1.394201, 3.587676
oddsratio(survivalTable, method = "wald") 

# X2 contingency test for survival to pupation
# Observed Frequencies
df_OF<-as.data.frame(matrix(nrow=3, ncol=4))
names(df_OF)<-c(" ","L. perennis Fed", "L. polyphyllus Fed", "Total")
df_OF[1,1]<- "Pupated"
df_OF[2,1]<- "Died"
df_OF[3,1]<-"Total"
df_OF[1,2:4]<-c(74, 48, 122)
df_OF[2,2:4]<-c(71, 103, 190)
df_OF[3,2:4]<-c(145, 151, 296)
head(df_OF)
# Expected Frequencies
df_EF<-as.data.frame(matrix(nrow=3, ncol=4))
names(df_EF)<-c(" ","L. perennis Fed", "L. polyphyllus Fed", "Total")
df_EF[1,1]<- "Pupated"
df_EF[2,1]<- "Died"
df_EF[3,1]<-"Total"
df_EF[1,2:4]<-c(59.76, 62.24, 122)
df_EF[2,2:4]<-c(85.24, 88.76, 190)
df_EF[3,2:4]<-c(145, 151, 296)
head(df_EF)
#X2 value = 11.309, df = 1, p < 0.01

#Remove environment clutter. 
rm(df_OF)
rm(df_EF)

#--------------------------------------------------------------------------------
# Does the chance of eclosure differ between feeding groups?

# Finding the percent eclosure 
# Only looking at 2024 data. Shows eclosed out of one generation
# These individuals were larvae in 2024 & pupae 2024-2025. eclosed in 2025
subsetEclose<- surv[ which(surv$Year == 2024),]
ecloseTable<-table(subsetEclose$Eclosure, subsetEclose$Treatment)
ecloseTable

# Total larvae in sundial feeding group = 81
# Total larvae in large leaf feeding group = 76
# Eclosures in sundial feeding group = 50
# Eclosures in large leaf feeding group = 20
50/81 # Sundial eclosure percentage: 62%
20/76 # Large Leaf eclosure percentage: 26%
70/157 # Total eclosure percentage: 45%

# Eclosure succes# Eclosure succes# Eclosure success diff4.516129ween feeding groups (OR = 4.516129, X2 = 21.5493, df = 1, p < 0.01)
# Odds Ratio = 4.516129, CI = 2.289602, 8.907846
oddsratio(ecloseTable, method = "wald")

# X2 contingency test for survival to pupation
# Observed Frequencies
df_OF<-as.data.frame(matrix(nrow=2, ncol=3))
names(df_OF)<-c(" ","Lupinus perennis", "Lupinus polyphyllus")
df_OF[1,1]<- "Eclosed"
df_OF[2,1]<- "Died"
df_OF[1,2:3]<-c(50, 20)
df_OF[2,2:3]<-c(31, 56)
head(df_OF)
# Expected Frequencies
df_EF<-as.data.frame(matrix(nrow=3, ncol=4))
names(df_EF)<-c(" ","L. perennis Fed", "L. polyphyllus Fed", "Total")
df_EF[1,1]<- "Eclosed"
df_EF[2,1]<- "Didn't Eclose"
df_EF[3,1]<-"Total"
df_EF[1,2:4]<-c(36.115, 33.885, 70)
df_EF[2,2:4]<-c(44.885, 42.115, 87)
df_EF[3,2:4]<-c(81, 76, 157)
head(df_EF)
#X2 value = 19.902, df = 1, p < 0.01

#Graph both mosaic plots together
par(mfrow=c(1,2))
mosaicplot(t(survivalTable), col=c("#9bbb59", "#463f3a"), cex.axis=1,
           xlab="Feeding Group", ylab="Proportion Survived", 
           main="Odds of Pupation")
mosaicplot(t(ecloseTable), col=c("#9bbb59", "#463f3a"), cex.axis=1,
           xlab="Feeding Group", ylab="Proportion Eclosed", 
           main="Odds of Eclosure")

#Remove environment clutter. 
rm(df_OF)
rm(df_EF)
rm(ecloseTable)
rm(survivalTable)
rm(subsetEclose)
rm(surv)

#--------------------------------------------------------------------------------
# Do pupal weights differ between feeding groups?

full<-read.csv("Statistics_FullLarvae.csv")

# Checking assumptions of a 2 way t-test. 
subsetS<- full[ which(full$Treatment == 'Lupinus perennis'),]
shapiro.test(subsetS$Mass..mg.) #p>0.05 normal dist
subsetL<- full[ which(full$Treatment == 'Lupinus polyphyllus'),]
shapiro.test(subsetL$Mass..mg.) #p>0.05 skewed dist
# Using the subset data with the outliers removed (pupal weight > 0.07g)
subsetOUT<- full[ which(full$Mass..mg. > 70), ]
subsetL<- subsetOUT[ which(subsetOUT$Treatment == 'Lupinus polyphyllus'),]
shapiro.test(subsetL$Mass..mg.) #p>0.05 normal dist
# Testing assumption of equal variance. 
leveneTest(Mass..mg. ~ Treatment, data=subsetOUT) #p>0.05 equal variance
# Assumptions met. Move to Two Sample T-Test.
t.test(subsetS$Mass..mg., subsetL$Mass..mg.)
# Pupal weights differ between feeding groups (t(96.805) = 9.7744, p = 4.196x10^-16).
# Graphing pupal weight data. 
ggplot(subsetOUT, aes(x=Treatment, y=Mass..mg., fill=Treatment))+
  geom_boxplot(show.legend=FALSE)+theme_classic()+
  scale_fill_manual(values=c("#9bbb59", "#277da1"))+
  xlab("Feeding Group")+ylab("Pupal Mass (mg)")+
  stat_summary(fun=mean, geom="point", shape=20, size=4, color="#CCC", fill="#CCC")
# Result:
# Mean weight for sundial lupine feeders is 0.11541730 g or 115.42 mg
# Mean weight for large leaf lupine feeders is 0.09669133 g or 96.69 mg
# 95% confidence interval: 0.01492350 0.02252843
# Standard deviation
sd(subsetS$Weight..g.)
se1<-(sd(subsetS$Weight..g.)/sqrt(length(subsetS$Weight..g.))) # 0.01045808 g or 10.46 mg
se1
sd(subsetL$Weight..g.) # 0.009932591 g or 9.93 mg
se2<-(sd(subsetL$Weight..g.)/sqrt(length(subsetL$Weight..g.)))
se2

#------------------------------------------------------------------------
# Does the number of days from hatch until pupation differ between feeding groups?

# Checking assumptions of 2 way t-test. 
subsetS<- full[ which(full$Treatment == 'Lupinus perennis'),]
shapiro.test(subsetS$Pupated..days.) #p<0.05 skewed dist
subsetL<- full[ which(full$Treatment == 'Lupinus polyphyllus'),] 
shapiro.test(subsetL$Pupated..days.) #p>0.05 normal dist
# Assumptions not met. Move to Wilcoxon. 
# Testing assumption of equal variance. 
leveneTest(Pupated..days. ~ Treatment, data=subsetOUT) #p<0.05 unequal variance - possibly from outlier in large leaf group that extends the range of data for days to pupation?
# Using the subset data with the outliers removed (pupal weight > 0.07g)
# Testing assumption of equal variance. 
leveneTest(Pupated..days. ~ Treatment, data=subsetOUT) #p>0.05 equal variance
# Wilcoxon Test. 
wilcox.test(Pupated..days. ~ Treatment, data=subsetOUT)
# Number of days until pupation differ between feeding groups (W=274.5, p=2.035x10^-14). 

# Plot the model and graph a boxplot comparing days to pupation. 
par(mfrow=c(1,2))
ggplot(subsetOUT, aes(x=Treatment, y=Pupated..days., fill=Treatment))+
  geom_boxplot(show.legend=FALSE)+theme_classic()+
  scale_fill_manual(values=c("#90be6d", "#277da1"))+
  xlab("Feeding Group")+ylab("Days to Pupation")+
  stat_summary(fun=mean, geom="point", shape=20, size=4, color="#CCC", fill="#CCC")
# Result:
# Median number of days to pupation for sundial lupine feeders is 32 days
median(subsetS$Pupated..days.)
# Median number of days to pupation for large-leaf lupine feeders is 39 days
median(subsetL$Pupated..days.)
# Standard deviation
sd(subsetS$Pupated..days.) # 2.33
sd(subsetL$Pupated..days.) # 4.02

# Remove environment clutter. 
rm(subsetS)
rm(subsetL)
rm(regress)
rm(rlm)
rm(full)


#------------------------------------------------------------------------
# Does the daily larval growth rate differ between feeding groups?

dailygrowthrate<-read.csv("Statistics_dailygrowthrate.csv")

# Checking assumptions of 2 way t-test. 
subset1<- dailygrowthrate[ which(dailygrowthrate$Treatment == 'Lupinus perennis'),]
shapiro.test(subset1$Daily.growth.rate) #p<0.05 skewed dist
shapiro.test(subset1$Log.transform) #p<0.05 skewed dist
shapiro.test(subset1$sqrt.transformation) #p<0.05 skewed dist
subset2<- dailygrowthrate[ which(dailygrowthrate$Treatment == 'Lupinus polyphyllus'),] 
shapiro.test(subset2$Daily.growth.rate) #p<0.05 skewed dist
shapiro.test(subset2$Log.transform) #p>0.05 normal dist
shapiro.test(subset2$sqrt.transformation) #p<0.05 skewed dist
# Assumptions not met. Move to Wilcoxon. 
# Testing assumption of equal variance. 
leveneTest(Daily.growth.rate ~ Treatment, data=dailygrowthrate) #p>0.05 equal
# Wilcoxon Test. 
wilcox.test(Daily.growth.rate ~ Treatment, data=dailygrowthrate)
# Result:
# Daily larval growth rate differs between feeding groups (W=2523, p=6.823x10^-12). 
median(subset1$Daily.growth.rate) # 0.3548786 mm/day
median(subset2$Daily.growth.rate) # 0.2658333 mm/day
# Graphing pupal weight data. 
ggplot(dailygrowthrate, aes(x=Treatment, y=Daily.growth.rate, fill=Treatment))+
  geom_boxplot(show.legend=FALSE)+theme_classic()+
  scale_fill_manual(values=c("#9bbb59", "#277da1"))+
  xlab("Feeding Group")+ylab("Daily Growth Rate (mm/day)")+
  stat_summary(fun=mean, geom="point", shape=20, size=4, color="#CCC", fill="#CCC")

#--------------------------------------------------------------------------------
# Do frosted elfins preferentially lay eggs on one lupine over the other?

laydata <-read.csv("Statistics_laydata.csv")

# Checking assumptions of 2 way t-test. 
subsetLayS<- laydata[ which(laydata$Location == 'Lupinus perennis'),]
shapiro.test(subsetLayS$Number.Eggs) #p<0.05, skewed dist
shapiro.test(subsetLayS$Log) #p<0.05, skewed dist
shapiro.test(subsetLayS$Sqrt) #p<0.05, skewed dist, transformations don't work
subsetLayL<- laydata[ which(laydata$Location == 'Lupinus polyphyllus'),]
shapiro.test(subsetLayL$Number.Eggs) #p<0.05, skewed dist
shapiro.test(subsetLayL$Log) #p<0.05, skewed dist
shapiro.test(subsetLayL$Sqrt) #p<0.05, skewed dist, transformations don't work
# Assumptions not met. Move to Wilcoxon. 
# Testing assumption of equal variance. 
leveneTest(Number.Eggs ~ Location, data=laydata) #p>0.05, equal variance
# Pivot from long to wide using your pair column
df_wide <- pivot_wider(laydata, id_cols = Female, names_from = Location, values_from = Number.Eggs)
# Pass the two columns directly 
# Wilcoxon Signed-Rank Test 
wilcox.test(df_wide$`Lupinus perennis`, df_wide$`Lupinus polyphyllus`, paired = TRUE)
# Result:
# More eggs laid on sundial lupine than large leaf lupine (V=136, p=0.0004647). 
# Median number of eggs laid on L. perennis is 3
median(subsetLayS$Number.Eggs)
# Median number of eggs laid on L. polyphyllus is 0
median(subsetLayL$Number.Eggs)
# Standard deviation
sd(subsetLayS$Number.Eggs) # 12.78
sd(subsetLayL$Number.Eggs) # 3.65

# Graphing. 
ggplot(laydata, aes(x=Location, y=Number.Eggs))+
  geom_boxplot()+
  scale_fill_manual(values = c("#90be6d", "#277da1"))+
  theme_classic()
  
# ggplot not working anymore (4/30/26), switched to base R 
boxplot(laydata$Number.Eggs ~ laydata$Location , 
        ylab="Eggs Laid")

#Remove environment clutter. 
rm(laydata)
