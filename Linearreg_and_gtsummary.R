
#clearing the workspace
cat("\014")        # Clear console
rm(list = ls())    # Clear environment (all objects)
graphics.off()     # Close all open plots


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
  ggpubr,           # used to create graphs
  Hmisc             # to run correlation coefficients
)

#imporint the babis data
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
    #lets specify the dplyr recode as it also exists in car with a different syntax
    #and R sees car be4 dplyr
    sex=dplyr::recode(sex, "1"="Male", "2"="Female"),
    #making it a factor
    sex=as.factor(sex)
  )
tabyl(babies_df$sex)

#for hypertension: 1=hypertensive, 2= non hypertensive
#we need to recode the hyp variable
babies_df <-  babies_df %>% 
  mutate(
    #lets specify the dplyr recode as it also exists in car with a different syntax
    #and R sees car be4 dplyr
    hyp=dplyr::recode(hyp, "1"="Hypertensive", "2"="Non Hypertensive"),
    #making it a factor
    hyp=as.factor(hyp)
  )

tabyl(babies_df$hyp)

#lets create a variable for age group we can use
summary(babies_df$matage)

#lest create 3 age groups so that we compare bweight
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


#LINEAR REGRESSION IN R

# simple Linear Regression: Equation of a line


#Visualization

#Create a scatter plot displaying 
#the bweight versus gestational age
#Add a smoothed line

ggplot(babies_df, aes(x=gestwks,y=bweight))+
  #gives a scatter plot
  geom_point()+
  #Add the regression line using geom_smooth()
  #and typing in lm as your method for creating the straight line
  geom_smooth(method = "lm")+
  #using theme_bw() to change the style
  theme_bw()+
  ggpubr::stat_regline_equation()+ #adds the equation of the line
  labs(
    x = "Gestational age in weeks",
       y = "Birth weight")

#----------------------------------------------------------
# computation
#R function lm() 

# bweight= b0+ b1 *gestwks

model <- lm(bweight ~ gestwks, data = babies_df) # creates a linear regression
model # gives only intercept and slope
summary(model) # Review the results

#-----------------------------
#plotting the model
#this plots four plots checking for the assumptions of the model
plot(model)

# 1. Residuals vs Fitted — checks linearity
# The points (residuals) should scatter randomly around the horizontal line at 0.
# There should be no clear pattern (no curve, funnel shape, or trend).

# 2. Normal Q-Q — checks if residuals are normally distributed
#Points should fall roughly along the diagonal line.

# 3. Scale-Location/Spread-Location — checks homoscedasticity (constant variance)
#Points should be randomly scattered with roughly equal spread across the x-axis.

# 4. Residuals vs Leverage — detects influential observations(outliers with high leverage)
# Most points should be in the middle, near leverage = 0.
# Check for points far away from others or outside the Cook’s distance dashed lines.


#or
par(mfrow = c(2, 2))  # Split the plotting panel into a 2 x 2 grid
plot(model)  # Plot the model information

par(mfrow = c(1, 1))  # Return plotting panel to 1 section

#------------------------------------------------------
#get the list of residuals
model.res<-resid(model)
model.res
 shapiro.test(model.res)

#plot the residual against the observed value of weight
plot(babies_df$gestwks,model.res, ylab="Residuals", xlab="Gestational age") 
abline(0, 0)                  # the horizon

#--------------------------------------------------------
# Transfromation to stablise the variance 
babies_df$loggestwks<-log(babies_df$gestwks)
babies_df$logbweight<-log(babies_df$bweight)
head(babies_df)

#Returning the regression model to stabilize the variance
modelog<-lm(logbweight~loggestwks, data=babies_df)
modelog # gives only intercept and slope 
summary(modelog) # Review results 

plot(modelog)

#get the list of residuals after transformation
model.res2<-resid(modelog)
model.res2

#plot the residual against the observed value of weight
plot(babies_df$gestwks,model.res2, ylab="Residuals", xlab="Gest age") 
abline(0, 0)
#Now the residuals have constant variance i.e the upper part is almost equal to the 
#lower part. 

#Gives four plots at once ie residuals and normal Q-Q plot 
par(mfrow=c(2,2)) # split the plotting panel into a 2*2 grid 
plot(modelog)

par(mfrow=c(1,1))

#1st plot is residuals vs fitted values for log weight
# 2nd plot is the plot for normality which shows that most 
# residuals fall on the regression line w/c indicates normality 

# using an aov()
model2<-aov(bweight ~ gestwks, data = babies_df)
summary(model2)


#b0=-4865.2    , b1=206.6   
#regression equation would be bweight=-865.2+206.6*gestwks
#the intercept (b0) is -865.2. It can be interpreted 
#as the predicted bweight for a zero gestwks.

#the regression beta coefficient for the variable
#gestwks (b1), also known as the slope, is 206.6
#This means that, for a gestational age equal to one unit, 
#we can expect an increase of 206.6 (206.6*1) units in bweight 



#Regression line

ggplot(babies_df, aes(gestwks, bweight)) +
  geom_point() +
  stat_smooth(method = "lm")

#Model summary
#We start by displaying the statistical
#summary of the model using the R function summary():

summary(model)

#Residual standard error (RSE), R-squared (R2) and the F-statistic are 
#metrics that are used to check how well the model fits to our data.

#The statistical hypotheses are as follow:

#Null hypothesis (H0): the coefficients are equal 
#to zero (i.e., no relationship between x and y)
#Alternative Hypothesis (Ha): the coefficients are
#not equal to zero (i.e., there is some relationship between x and y)


#In our example, both the p-values for the intercept 
#and the predictor variable are highly significant, 
#so we can reject the null hypothesis and accept 
#the alternative hypothesis, which means that there
#is a significant association between 
#the predictor and the outcome variables.

confint(model) # Confidence interval for the whole model

confint(model, 'gestwks', level=0.95) # CI for a specific variable

#summary
#RSE: Closer to zero the better
#R-Squared: Higher the better
#F-statistic: Higher the better

glimpse(babies_df)


########Multiple regression########
#Scatter plot in one page/all graphs in one page
#the par( ) function, you can include the 
#option mfrow=c(nrows, ncols)
#to create a matrix of nrows x ncols plots
# 4 figures arranged in 2 rows and 2 columns
graphics.off()

#par(mfrow=c(2,2)) #the plots will be arranged by rows
par(mfcol=c(2,2))#the plots will be arranged by columns

plot(bweight~matage, data=babies_df) # for maternal age
plot(bweight~hyp, data=babies_df) # for hypertension
plot(bweight~gestwks, data=babies_df) # for gestational age
plot(bweight~sex, data=babies_df) # for sex of the baby

# Back to the original graphics device
par(mfrow = c(1, 1))

model3<-lm(bweight~matage+gestwks+hyp+sex, data=babies_df)

summary(model3)

confint(model3,  level=0.95)

#Alternatively: if all the variables in the dataframe are to be included
model4<-lm(bweight ~ ., data = babies_df)
summary(model4)

#--------------------------------------------------------------

###logistic regression
#using hypertension as the outcome variable
#we will use the glm() function, 
#we must change the categories to 1 and 0

babies_df <- babies_df %>% 
  mutate(
    hyp_response= ifelse(hyp=="Hypertensive",1,0)
  )

tabyl(babies_df$hyp_response)

#univariate logistic

lg_model <- glm(hyp~ age_group, family = binomial(link = "logit"), data = babies_df)
summary(lg_model)
  
#we can alter the base/reference category by using fct_relevel()
babies_df %>% 
  mutate(
    age_group= fct_relevel(age_group, "31–34 years", after = 0)
  ) %>% 
  glm(formula= hyp_response~ age_group, family = binomial(link = "logit")) %>% 
  summary()
  
#getting the odds ratios, we pass the model to tidy()
lg_model <- glm(hyp_response~ age_group, family = binomial(link = "logit"), data = babies_df) %>% 
  tidy(exponentiate=TRUE, conf.int=TRUE)
  
lg_model  
############gtsummary##############################################3
#for gt summary, 
#when used, we get ready tables
#we are going to use the inbuilt trial data

#loading the trial data fro gtsummary
trial <- trial
head(trial)

colSums(is.na(trial))
#use help to get more inforation about this dataset
#help(trial)

#usning the tbl_summary
#this is used to summarise the data frame
#eg
table1 <- babies_df %>% 
  tbl_summary(
    include = c(matage,sex,age_group,gestwks)
  )
table1

#or
tab1 <- babies_df %>% 
  select(matage,sex,age_group,gestwks) %>% 
  tbl_summary()
tab1

####=====Add_on functions in gtsummary()======########
#add_*() adds additional columb of statistics or info  eg pvalues, overall statistics ets
#modify_*() modify table headers, spanning headers, footnotes and more
#bold_*()/italicize_*() style labels, variables levels, significant pvalues


###we can also tabulate by a variable eg trt
table2 <- babies_df %>% 
  tbl_summary(
    include = c(matage,sex,age_group,gestwks),
    by=hyp, #split the table by group
    missing = "no", #do not include the missing data: it can also be "all", "ifany"
    label = age_group~ "Marternal age groups",
    digits = list(all_categorical()~c(0,2),#odp for count and 2dps for p
                  all_continuous()~2), #2dps for all continous variables
  ) %>% 
  add_n() %>% #adds a column with total non missing observations
  add_p() %>% #test for a difference between groups
  modify_header(label="**Variable**") %>% # update the column header
  bold_labels() %>% #bolds the variable labels
  add_overall()
table2


###we can also report mean instead of mediam
table3 <- babies_df %>%
  select(
    matage,sex,age_group,gestwks,hyp
  ) %>% 
  tbl_summary(
    by=hyp, #split the table by group
    missing = "no", #do not include the missing data
    percent = "row", #reporting row percentages or column by adding "col"
    label = age_group~ "Marternal age groups",
    digits = list(all_categorical()~c(0,2),#odp for count and 2dps for p
                  all_continuous()~2), #2dps for all continous variables
    statistic = all_continuous()~"{mean} ({sd})"
  ) %>% 
  add_n() %>% #adds a column with total non missing observations
  add_p() %>% #test for a difference between groups
  modify_header(label="**Variable**") %>% # update the column header
  bold_labels() %>% #bolds the variable labels
  add_overall() %>% 
  modify_spanning_header( #adding a spanning header
    update = all_stat_cols()~"**Hypertension status**"
  ) %>% 
  modify_footnote(
    update = all_stat_cols()~"Mean (SD) for continous; n (%) for catecorical"
  )
table3


###Save Individual Tables
# table3 %>%  
#   as_gt() %>% 
#   gt::gtsave(filename = "demograpics by hypertension.docx") # use extensions .png, .html, .docx, .rtf, .tex, .ltx


####===tbl_cross() for cross tabulation===###
#its a wrapper for tbl_summary() for n*m tables
cross_tab <- babies_df %>% 
  select(sex,age_group) %>% 
  tbl_cross(
    row = sex,
    col = age_group,
    margin = "row", #add row totals
    missing = "no"
  ) %>% 
  add_p()
cross_tab

#you can also specify the test you want eg chi.square or fisher test
cross_tab1 <- babies_df %>% 
  select(sex,age_group) %>% 
  tbl_cross(
    row = sex,
    col = age_group,
    margin = "row", #add row totals
    missing = "no"
  ) %>% 
  add_p(
    test= everything()~"chisq.test"
  )
cross_tab1
####################################################################

######===tbl_regression() ====####
#for summarizing regression models

m1 <- glm(
  hyp~ age_group+sex+gestwks+bweight,
  data = babies_df,
  family = binomial(link = "logit") #logistic model
)

#the traditional method
summary(m1)

#using basic tbl_regression()
m1_tbl1 <- 
  tbl_regression(
    m1
  )
m1_tbl1

#customizing tbl_regression()
m1_tbl2 <- 
  tbl_regression(
    m1,
    exponentiate = TRUE, #to display odds ratios
    intercept = FALSE
  ) %>% 
  add_global_p() %>% #reports a single pvalue for a variable
  add_glance_table(
    include = c(nobs,logLik, AIC,BIC)
  )
m1_tbl2

#checking for datasets in r
help(package = "datasets")



#customizing tbl_regression()
m1_tbl3 <- 
  tbl_regression(
    m1,
    exponentiate = TRUE, #to display odds ratios
    intercept = FALSE,
    estimate_fun = ~style_sigfig(.x, digits = 2), # round to 2 significant digits
    conf.int = TRUE # Show 95% CI
  ) %>% 
  add_glance_table(
    include = c(nobs,logLik, AIC,BIC)
  ) %>% 
  add_significance_stars(
    pattern = "{estimate} ({conf.low}, {conf.high}){stars}",
    hide_se = TRUE
  ) %>%
  modify_header(estimate ~ "**OR (95% CI)**")
m1_tbl3

#customizing tbl_regression()
m1_tbl4 <- 
  tbl_regression(
    m1,
    exponentiate = TRUE, #to display odds ratios
    intercept = FALSE,
    estimate_fun = ~style_sigfig(.x, digits = 2), # round to 2 significant digits
    conf.int = TRUE # Show 95% CI
  ) %>% 
  add_glance_table(
    include = c(nobs,logLik, AIC,BIC)
  ) %>% 
  add_significance_stars(
    pattern = "{estimate} ({conf.low}, {conf.high}){stars}",
    hide_se = TRUE
  ) %>%
  modify_header(estimate ~ "**OR (95% CI)**")
m1_tbl4
