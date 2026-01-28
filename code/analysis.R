###### Statistics and Data Science UC3M
###### ASSOCIATIVE ANALYSIS AND REGRESSION 
###### Examining Alcohol Consumption per capita and GDP 

### OLIVIA BLANTZ 

########################################
##### ASSOCIATIVE ANALYIS & REGRESSION
########################################

### Libraries 
library(tidyverse)
library(knitr)
library(kableExtra)
library(descr)
library(ggplot2)
library(dbplyr)
library(ggpubr)
library(Rmisc)
library(lattice)
library(plyr)
library(psych)
library(Hmisc)
library(tidyr)
library(gplots) # For balloonplot
library(lsr) # For Cramers'V
library(corrplot)
library(PerformanceAnalytics)

#########
#DATA 
######### 

life <- read.csv2("Lifeexpectancy.csv")
#adding new column "GDP_grouped"
life <- life |> 
  mutate(GDP_grouped = case_when(
    life$GDP <= 1000 ~ "1 Low",
    life$GDP <= 5000 ~ "2 Low/Mid",
    life$GDP <= 15000 ~ "3 Up/Mid",
    life$GDP > 15000 ~ "4 High")) 
#new element - as vector
GDP_grouped <- case_when(
  life$GDP <= 1000 ~ "1 Low",
  life$GDP <= 5000 ~ "2 Low/Mid",
  life$GDP <= 15000 ~ "3 Up/Mid",
  life$GDP > 15000 ~ "4 High")
#adding new column "Alc_grouped"
life <- life |>
  mutate(Alc_grouped = case_when(
    life$Alcohol <= 4  ~ "(1) Low",
    life$Alcohol <= 8  ~ "(2) Medium",
    life$Alcohol <= 20 ~ "(3) High"))

#new element - as vector
Alc_grouped <- case_when(
  life$Alcohol <= 4  ~ "(1) Low",
  life$Alcohol <= 8  ~ "(2) Medium",
  life$Alcohol <= 20 ~ "(3) High")


##### ASSOCIATIVE ANALYIS
#Contingency tables and chi-square test: Alc_Grouped and Status
#------------------------------------------------------------------------------

# 1. Contingency table for Alcohol consumption (grouped) and Status
ConTtable<-table(life$Status,life$Alc_grouped)
ConTtable
RConTtable<-prop.table(ConTtable)*100
RConTtable

# 2. Graphical visualization of the table.
balloonplot(t(RConTtable), main ="Contigency Table Plot", xlab ="Alc Consumption", ylab="Status",
            label = FALSE, show.margins = FALSE)
#PERCENTAGE OF TOTAL OBSERVATIONS in each cross categories 

#3. Chi-squared Test
chisq_stat_alc <- chisq.test(life$Status, y=life$Alc_grouped)
chisq_stat_alc
cramersV(ConTtable)

#Contingency tables and chi-square test: Alc_Grouped and GDP_grouped
#------------------------------------------------------------------------------
# 1. Contingency table for Alcohol consumption (grouped) and Status
ConTtable2<-table(life$GDP_grouped,life$Alc_grouped)
ConTtable2
RConTtable2<-prop.table(ConTtable2)*100
RConTtable2

# 2. Graphical visualization of the table.
balloonplot(t(RConTtable2), main ="Contigency Table Plot", xlab ="Alc Consumption", ylab="GDP",
            label = FALSE, show.margins = FALSE)
#PERCENTAGE OF TOTAL OBSERVATIONS in each cross categories 

#3. Chi-squared Test
chisq_GDP_alc <- chisq.test(life$GDP_grouped, y=life$Alc_grouped)
chisq_GDP_alc
cramersV(ConTtable2)

#Correlation Analysis of the correlation among alcohol use and other quantitative variables. 
#-------------------------------------------------------------------------
#dataframe with relevant variables 
life.df <- data.frame(life[1:2938, c(7,8,17,21,22)])

##cleaning data
life.df <- life.df |> drop_na()

#correlation matrix
res <- round(cor(life.df),2)
res
### we can see schooling has the strongest correlation coeff

#correlation matrix with p-values
res2 <- rcorr(as.matrix(life.df))
res2

#Visualization of the data matrix
corrplot(res, type = "upper", order = "hclust", 
         tl.col = "black", tl.srt = 45, 
         tl.cex = 0.8,  # Slightly smaller text
         mar = c(0,0,1,0))  # Adjust margins



### FOCUSED matrix of scatter plots
### only with most relevant quantitative variables 

my_data <- life.df.3[ c('Alcohol','percentage.expenditure', 'GDP', 
                         'Income.composition.of.resources', 'Schooling')]
chart.Correlation(my_data, histogram=TRUE,pch="+")
### we can see the p-values are all statistically significant, represented by three stars
### strongest correlation coeff is for schooling, with 0.56. 
### we will continue with models regarding these variables, and STATUS as represented by our chi-squared


##### REGRESSION ANALYSIS
#-----------------------------------------------------------------------------------------
### start with original research question, just to observe 
### best regression line, Alcohol and GDP
ggplot(life,aes(x=GDP, y=Alcohol)) +
  geom_point() +
  geom_smooth(method='lm') 

### THEN, the most important predictor of alcohol (schooling)
### best regression line, schooling and Alcohol
ggplot(life,aes(x=Schooling, y=Alcohol)) +
  geom_point() +
  geom_smooth(method='lm') 


### EXTRA 
## OTHER NOTABLE REGRESSION LINES (NOT related to research question) but showing strong correlation 

### best regression line, GDP and percentage.expenditure 
ggplot(life,aes(x=GDP, y=percentage.expenditure)) +
  geom_point() +
  geom_smooth(method='lm') 
### correlation coeff of 0.92
### Obvious correlation, when you have a higher GDP you can spend more.
### BUT definition = "Expenditure on health as a percentage of GDP per capita(%)" 
### indicates countries spend higher percentage on health when they have higher total GDP

### best regression line, Schooling and Income composition of Resources 
ggplot(life,aes(x=Schooling, y=Income.composition.of.resources)) +
  geom_point() +
  geom_smooth(method='lm') 
### seems highly correlated, with 0.8 correlation coeff and significant p-value


##### MODELING
#-----------------------------------------------------------------------------------------
##MODEL For Prediction of Alcohol Consumption

#Multiple regression

#Dropping certain variables 
#Dropping the country variable, to make easier to interpret 
#Dropping the alc_grouped and gdp_grouped variables

life.model <- life 
life.model$Country = NULL
life.model$GDP_grouped = NULL
life.model$Alc_grouped = NULL

model1 <- lm(Alcohol ~ ., data = life.model)
summary(model1)
### model explains 0.58 (r-squared)

## We will remove the insignificant variables.

model2 <- lm(Alcohol ~ Year + Status + Life.expectancy + Adult.Mortality + infant.deaths +
               under.five.deaths + Total.expenditure + Diphtheria + thinness..1.19.years + 
               Income.composition.of.resources + Schooling, data = life.model)
summary(model2)
## explains even less, r-squared is 0.5118. 

model2.1 <- lm(Alcohol ~ Year + Status + Life.expectancy + Adult.Mortality + infant.deaths +
               under.five.deaths + Total.expenditure + thinness..1.19.years + 
                 Schooling, data = life.model)
summary(model2.1)
## r-squared: 0.5107 

model2.2 <- lm(Alcohol ~ Year + Status + Adult.Mortality + infant.deaths +
                 under.five.deaths + Total.expenditure + thinness..1.19.years + 
                 Schooling, data = life.model)
summary(model2.2)
### r-squared: 0.51 

###only taking with VERY smallest p-values 
model2.3 <- lm(Alcohol ~ Status + thinness..1.19.years + 
                 Schooling, data = life.model)
summary(model2.3)
### r-squared falls to 0.43

model2.4 <- lm(Alcohol ~ Status + Schooling, data = life.model)
summary(model2.4)
##r-squared falls to 0.42

#summary of the "model" - this code gives us the p-value of the ANOVA test 
# we should delete the irrelevant variables from the model 

#multiple r-squared: the percentage of the variability that can be explained with the model 
#if r-squared is HIGH, it is explaining a LOT of the variability 
#but, when we include more variables, artificially the r-squared increases 

### check each individual model... 

### model only schooling
model3<-lm(Alcohol~Schooling, data = life.model)
summary(model3) 
## r-squared 0.3115

## only GDP (original)
model4<-lm(Alcohol~GDP, data = life.model)
summary(model4) 
### R-squared is only 0.13 (low p-value) 

## only percent.expenditure (original)
model5<-lm(Alcohol~ percentage.expenditure, data = life.model)
summary(model5) 

## income.comp.of.resources
model6<-lm(Alcohol~ Income.composition.of.resources, data = life.model)
summary(model6) 

## status model
model7<-lm(Alcohol~ Status, data = life.model)
summary(model7) 

### OTHER MODELS: EXTRA
#-------------------------------------------------------------------------------
model8<-lm(percentage.expenditure ~ GDP, data = life.model)
summary(model8)
## r-squared 0.81

model9<-lm(Schooling ~ Income.composition.of.resources, data = life.model)
summary(model9) 
## r-squared 0.65

