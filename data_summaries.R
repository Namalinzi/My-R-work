#clearing the workspace
cat("\014")        # Clear console
rm(list = ls())    # Clear environment (all objects)
graphics.off()     # Close all open plots

####Descriptive statistics/ tables########
#as, it states, it gives us an overview of the data

#setting working directory
getwd()
setwd("C:/Users/LENOVO/Desktop/R basics training/datasets")

#importing the necessary libraries
#let us make use of the pacman::p_load() function
# it installs the started library and loads it if necessary


pacman::p_load(
  rio,          # File import
  skimr,        # get overview of data
  tidyverse,    # data management + ggplot2 graphics 
  gtsummary,    # summary statistics and tests
  rstatix,      # summary statistics and statistical tests
  janitor,      # adding totals and percents to tables
  scales,       # easily convert proportions to percents  
  flextable ,    # converting tables to pretty images
  car,           #contains qqPlot function
  corrr ,          # for correlations
  ggpubr,           # used to create correlation graphs
  Hmisc             # to run correlation coefficients
)


#importing the babis data
babies_df <- import("Babies.dta") #shortcut for the assignment operator: Alt + -

#lets now start exploring the data

#checking for the structure of the dataframe
str(babies_df)

#we can also use glimpse: gives a better view than str()
glimpse(babies_df)

#checking for dimension of df
dim(babies_df)

#checking for missing values
anyNA(babies_df)
any(is.na(babies_df))

#summing all missing values
sum(is.na(babies_df))

#missing by column
colSums(is.na(babies_df))

#we need to recode the sex variable
babies_df <-  babies_df %>% #pipe operator, keyboard shortcut: Ctrl + shift + M
  mutate(
    sex_recode=dplyr::recode(sex, "1"="Male", "2"="Female"),
    hyp_recode=dplyr::recode(hyp, "1"="Hypertensive", "2"="Non Hypertensive"),
    #making it a factor
    hyp_recode=as.factor(hyp_recode),
    hyp_recode=as.factor(hyp_recode)
  )

#checking if the changes effected
babies_df %>% 
  select(sex,hyp,hyp_recode,sex_recode) %>% 
  head(10)


# we can also do some visaulisions of the variables 
#for matage: let us use a histogram
ggplot(babies_df, aes(x=matage))+
  geom_histogram()

#Qn: what can we say about matage distribution from the plot?


#for matage: let us use a boxplot
ggplot(babies_df, aes(x=gestwks))+
  geom_boxplot()

ggplot(babies_df, aes(x=gestwks))+
  geom_histogram()
#Qn: what can we say about gestation age distribution from the plot?


#for sex: let us use a bar
ggplot(babies_df, aes(x=sex_recode))+
  geom_bar()

#etc of the visualizations as the analysis my need

#############now summary statistcs#####################

## 1.1 summary() base r function
#we can use base functions to get summary statistics for a numeric column
#However we cant get all the useful stats using summary()

#getting the summary of the entire dataframe
summary(babies_df)

#lets get the summary of matage
summary(babies_df$matage)

## we can access and save one specific part of it by indexing
#eg mean
summary(babies_df$matage)[[2]]


#exercise: Repeat the indexing for the other summaries using indexing

# we can also get individual statistics separately with base R
#eg the mean, median, quantile, standard deviation,,range
#Caution: When there is any missing values in the data, we ignore then using na.rm=TRUE
#otherswise, we get NA as the outcome

###mean
#with missing values
mean(babies_df$matage)

#importing babies2
df <- import("Babies2.dta")

##exporting datasets
export(df,"df.csv")#csv
export(df,"df.xlsx")#excel file
export(df,"df.sav")#spss file

#checking for missing values
any(is.na(df))
colSums(is.na(df))
head(df,10)

#mean with missing values
mean(df$bweight)

#without missing values
mean(df$bweight, na.rm = TRUE) # na.rm means remove missing values




###Quantile
quantile(babies_df$gestwks,0.75) #for 3rd quartile
quantile(babies_df$gestwks,0.5) #for 2nd quartile/median
quantile(babies_df$gestwks,0.25) #for 1st quartile
IQR(babies_df$gestwks) ##note this is not a baser function its rstats
# exercise: please try out all thse base r functions for any numerical variable you want to explore
#max(), min(), median(), mean(), quantile(), sd(), and range()

###1.2 using the get_summary_stats() function from the ggpubr package
#this returns summary statistics as a df
#now lets start using the pipe (%>%) operator ()
#the short cut for getting it is: Ctrl+Shift+M for windows

babies_df %>% 
  #lets select all the numerical variables fron the df
  select(matage,bweight,gestwks) %>% 
  ggpubr::get_summary_stats(type = "common")  # summary stats to return


##using dplyr summarise() fuction
summ_stat <- babies_df %>% 
  dplyr::summarise(mean_matage=mean(matage, na.rm=T), #
                   sd_matage= sd(matage, na.rm=T),
                   median_matage=median(matage, na.rm=T),
                   q25_matage= quantile(matage,0.25),
                   q75_matage= quantile(matage,0.75),
                   min_matage= min(matage),
                   max_matage=max(matage)
                   
  )
summ_stat


#grouping the summary stats by a categorical variable. we use a groupby
summ_stat1 <- babies_df %>% 
  group_by(sex_recode) %>% 
  dplyr::summarise(mean_matage=mean(matage, na.rm=T), #
                   sd_matage= sd(matage, na.rm=T),
                   median_matage=median(matage, na.rm=T),
                   q25_matage= quantile(matage,0.25),
                   q75_matage= quantile(matage,0.75),
                   min_matage= min(matage),
                   max_matage=max(matage)
                   
  )
summ_stat1

summ_stat2 <- babies_df %>% 
  group_by(hyp_recode) %>% 
  dplyr::summarise(mean_matage=mean(matage, na.rm=T), #
                   sd_matage= sd(matage, na.rm=T),
                   median_matage=median(matage, na.rm=T),
                   q25_matage= quantile(matage,0.25),
                   q75_matage= quantile(matage,0.75),
                   min_matage= min(matage),
                   max_matage=max(matage)
                   
  )
summ_stat2

##===================================================================================
##sink() functionS
##it helps us have a summary of outputs in a text file, a log file

sink("Babies.txt") # it has to be .txt. start logging
#for hyp
babies_df %>% 
  group_by(hyp) %>% 
  summarise(bweight_mean=mean(bweight), # if the summaries fails, import the dplyr library
            matage_mean=mean(matage),
            gestwks_mean=mean(gestwks))
#for sex
babies_df %>% 
  group_by(sex_recode) %>% 
  dplyr::summarise(mean_matage=mean(matage, na.rm=T), #
                   sd_matage= sd(matage, na.rm=T),
                   median_matage=median(matage, na.rm=T),
                   q25_matage= quantile(matage,0.25),
                   q75_matage= quantile(matage,0.75),
                   min_matage= min(matage),
                   max_matage=max(matage)
                   
  )


sink() # this tells us to stop logging
##===================================================================================



###1.3 now using the janitor package
#it uses the tabyl() function to produce/create tabulations and cross tabulations
#it uses the "adorn" which can be used to modify the output

#table() from base r: it only give us the counts for a given category not percents
table(babies_df$sex_recode)

#tabulating for sex
babies_df %>% 
  tabyl(sex_recode)

#tabulating for hyp
babies_df %>% 
  tabyl(hyp_recode)

#making them proportion:
babies_df %>% 
  tabyl(hyp) %>% 
  adorn_pct_formatting()

##now using tabyl for crosstabulations
#cross tabulations are used to tabulate 2 categorical varaibles
babies_df %>% 
  tabyl(sex_recode,hyp_recode)

# now modifying the table with adorn
babies_df %>% 
  tabyl(sex_recode,hyp_recode) %>% 
  adorn_percentages() # converts counts to proportions

#table with percents instead of proportions
babies_df %>% 
  tabyl(sex_recode,hyp_recode) %>% 
  adorn_percentages() %>% # converts counts to proportions
  adorn_pct_formatting() #converts proportions to percents

### adding total row and row percent
babies_df %>% 
  tabyl(sex_recode,hyp_recode) %>% 
  adorn_totals(where = "row") %>% #adds row total
  adorn_percentages(denominator = "row") %>% # convert counts to proportions
  adorn_pct_formatting(digits = 1) # convert proportions to percents to 1dp

### adding total row and col percent
babies_df %>% 
  tabyl(sex_recode,hyp_recode) %>% 
  adorn_totals(where = "row") %>% #adds row total
  adorn_percentages(denominator = "col") %>% # convert counts to proportions
  adorn_pct_formatting(digits = 1) # convert proportions to percents to 1dp

### adding total col and col percent
babies_df %>% 
  tabyl(sex,hyp) %>% 
  adorn_totals(where = "col") %>% #adds row total
  adorn_percentages(denominator = "col") %>% # convert counts to proportions
  adorn_pct_formatting(digits = 1) # convert proportions to percents to 1dp

### adding total row and col percent; adding row and col names
babies_df %>% 
  tabyl(sex_recode,hyp_recode) %>% 
  adorn_totals(where = "row") %>% #adds row total
  adorn_percentages(denominator = "row") %>% # convert counts to proportions
  adorn_pct_formatting(digits = 1) %>%  # convert proportions to percents to 1dp
  adorn_ns(position = "front") %>%      # displays as "count (percent)"
  adorn_title(                          # adjust titles
    row_name = "Baby's sex",
    col_name = "Hypertention status"
  )

#now printing the table using flextable
babies_df %>% 
  tabyl(sex_recode,hyp_recode) %>% 
  adorn_totals(where = "row") %>% #adds row total
  adorn_percentages(denominator = "row") %>% # convert counts to proportions
  adorn_pct_formatting(digits = 1) %>%  # convert proportions to percents to 1dp
  adorn_ns(position = "front") %>%      # displays as "count (percent)"
  adorn_title(                          # adjust titles
    row_name = "Baby's sex",
    col_name = "Hypertention status",
    placement = "combined"       #this is necessary to print as image
  ) %>% 
  flextable::flextable() %>% #converts to prett image
  flextable::autofit() %>%  #formats to one line per row
  flextable::save_as_docx(path = "table1.docx")
##########################========================================  

####2.0 statistical tests and hypothesis#########
#statistical hypothesis is the claim about the population parameter
#eg: is the mean birth weight equal to 3000g?
##hypothesis testing is the procedure used to reject or fail to reject the statistical hypothesis

#we can also apply statistical tests on tabyls
#these are chisq.test() or the fisher.test()
#note that missing values are not allowed so they should be excluded from 
#the tabyl with show_na=FALSE

####2.1 chisquare test of independence
#its a test use to to examine relationship/association between two categorical variables
#its used when the sample size is at least five (>=5) in each cell
#it compares the observed vs the expected counts: its sum(O-E)^2/E
#O is observed frequency, E=expected frequency


#example: Is  baby's sex associated with hypertension?
#Stating hypothesis
#H0:baby's sex associated is with hypertension
#Ha:baby's sex associated is not with hypertension

sex_by_hyp <- babies_df %>% 
  tabyl(sex_recode,hyp_recode, show_na = FALSE)
sex_by_hyp

janitor::chisq.test(sex_by_hyp)


#Qn: what can we conclude about the results

###2.2 fishers exact test/ non parametic test
#this is an alternative test for chisquare test.
#it is also use for two categorical variable
#note that we use it if any of the cells has count <5;it aorks for small sample sizes

#example: let's assume in the above example one cell is <5 ad apply fishers test
janitor::fisher.test(sex_by_hyp)
#==========================================================================

#######2.3 Ttests: student's t-Test
#they are parametric tests used to determine whether there is a significant difference between the
#means of some numeric variables
#Note: by default, t.test() conducts a two-sided test
##for the case of one sided test, we need to specify the alternative arg as either
### alternative="less" or  alternative="greater"

#or use the shapiro test for the normality of bweight
#Ho: bweight is normally distributed
#Ha: bweight is not normally distributed
stats::shapiro.test(babies_df$bweight)

##2.3.1 One sample t test
#it use used to determine if the mean of a sinsle sample is statistically
#different from a known specified value.

#ttest an be used to get the CI of the mean
#by default it gives the 95%CI but can be changed to eg 90% using conf.int=0.9

#qn: is the mean birth weight  equal zero?
#state the hypothesis
#HO: mu=0
#Ha: mu!=0

#to get the 95%CI for the mean bweight
stats::t.test(babies_df$bweight)

#qn: is mean bweight less than 3200grams at a 99%CI?
#state the hypothesis
#HO: mu>=3200
#Ha: mu<3200
stats::t.test(babies_df$bweight, alternative = "less", conf.level = 0.99,mu=3200)

##2.3.2 independent sample t test
#it compares the mean of two independent groups
#eg is the mean bweight of male babies same for females

####solution###
#state the hypotheis
#Ho: mu1=mu2/mu1-mu2=0
#Ha:mu1!=mu2/mu1-mu2!=0

#we can first visualise the relationship
#a side-by-side boxplot can b used to observe the difference

ggplot(babies_df, aes(x=sex_recode, y=bweight))+
  geom_boxplot()
#qn: what can we say about the visualized relatioship?

#now testing
stats::t.test(bweight~sex_recode, data = babies_df)

#alternative syntax
stats::t.test(babies_df$bweight~babies_df$sex_recode)

kruskal.test(babies_df$bweight~babies_df$sex_recode)

#Qn: what can we say about the results

#note: by default, R assumes unequall variance between groups
#if the variances are equal in both groups, we add arg equal.var=TRUE

#lets check and see whether the variances are equal for males and females
#hypothesis
#H0: Variance is same
#Ha: variance  not the same

stats::var.test(bweight~sex_recode, data = babies_df)
#the resuts indicate the variances are not equal

#if they were equal, we could add equal.var=T
stats::t.test(bweight~sex, data = babies_df, equal.var=TRUE)

#Qn: is the bweight of the hypertensive mothers less than that of non hypertensive ones?  


##2.3.3 paired sample t test
#its compares means of the same/dependent group at two different times
#like comapring weigth before and after a suppliment for the same population
#we add the arg paired=TRUE in test
#eg lets create wait before and after
weight_before <- c(50,55,52,60,58,54)
weight_after <- c(52,57,50,63,60,56)

#qn: is weight after sumpliment better?
#hypotheisis
#H0: weight after <= weight before
#Ha: weight after > weight before


stats::t.test(weight_before,weight_after, paired = T, alternative = "greater")

#since the qn is asking whether the supliment made weight better, lets start
##with the after weight
stats::t.test(weight_after,weight_before, paired = T, alternative = "greater")
#############################################################

#####analysis of variance (ANOVA)#########
#its a parametric test that compares the mean of 3 or more groups/categories
#it compares the variance within and between the groups
#if the between var is significantly larger than the within var, then the groups are said to be different
#we will focus on one way ANOVA
#it assumes independence of observations, normality of the residuals


#lets create a variable for age group we can use
summary(babies_df$matage)

#lest create 3 age groups so that we comapare bweight
babies_df <- babies_df %>% 
  mutate(
    age_group= case_when(
      matage<31 ~"<31 years",
      matage>=31 & matage<=34 ~"31–34 years",
      matage>34~"35+ years"
    ),
    #making it a factor
    age_group=factor(age_group,
                     levels = c("<31 years", "31–34 years", "35+ years"))
  )

#checking for the changes
babies_df %>% 
  select(matage,age_group) %>% 
  head()

#visualising bweight by age_group
ggplot(babies_df,
       aes(x=age_group, y=bweight,colour = age_group))+
  geom_jitter()+ ##this avoids the overlap of points on the geom_point()
  theme(legend.position = "none") #removes the legend

ggplot(babies_df,
       aes(x=age_group, y=bweight,colour = age_group))+
  geom_point()+ ##this avoids the overlap of points on the geom_point()
  theme(legend.position = "none") #removes the legend

#QN: from the plot, can we conclude that the mean weight differ between the 3 groups?

#ANOVA test to compare bweight by agegroup
#Ho:all the means are equal/mu1=mu2=mu3=0
#Ha: atleast one mean is different/mu1!=0

# Compute the analysis of variance
bweight_aov <- aov(bweight~age_group, data = babies_df)
# Summary of the analysis
summary(bweight_aov)

#The output includes the columns F value 
#and Pr(>F) corresponding to the p-value of the test.

#Interpret the result of one-way ANOVA tests
#As the p-value is greater than the significance 
#level 0.05, we can conclude that there are 
#no significant differences between the groups

###note: the anova is used when all its assumptions are fulfilled
#eg normality of the residuals, homoginity of var, etc
#for normality of the residuals we can use the QQplot and histogram
par(mfrow=c(1,2)) # Split the plotting panel into a 1 x 2 grid

#histogram
hist(bweight_aov$residuals)

#QQ plot
#library(car) #this contains qqplot
car::qqPlot(bweight_aov$residuals,
            id=FALSE) #id=FALSE to remove the point identification

#taking it back to default plots display
par(mfrow=c(1,1))

#or use the shapiro test for the normality of the residuals
#Ho: data is normally distributed
#Ha: data is not normally distributed
stats::shapiro.test(bweight_aov$residuals)

kruskal.test(bweight~age_group, data = babies_df)

###NOte:
#most of the times, the data are not normally distributed and therefore we use the non parametric tests
#the non_parametric methods use the median instead of the mean which is affected by outliers hence better.
#for comparing two groups,we use Wilcoxon rank sum test
#for two or more, we use the Kruskal-wallis test

##EXERCISE" TRY TO EXPLORE THE NON PARAMETIC TESTS############

###############################################################################################

