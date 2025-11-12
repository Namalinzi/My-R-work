
getwd()

#Loading necessary libraries
library(rio)
library(tidyverse)
library(dplyr)
library(janitor)

getwd()

enrol_1 <- import("enrol_1.dta")

#explore
head(enrol_1)
dim(enrol_1)
glimpse(enrol_1) #used in place of str() function
slice_head(enrol_1,n=10)
slice_tail(enrol_1, n=10)


####Using mutate####
##creating a numeric variable
#creating a new variable storing the squares of age
enrol_1 <- enrol_1 %>% 
  mutate(agenew=age^2)

dim(enrol_1)

#checking the new variable created
enrol_1 %>% 
  select(age, agenew) %>%  #focusing only on the two variables of interest
  slice_head(n=5)

#create a new variable called age5yr storing age divided by 5
enrol_1 <- enrol_1 %>% 
  mutate(age5yr=age/5)

#checking the new variable created
enrol_1 %>% 
  select(age, age5yr) %>%  #focusing only on the two variables of interest
  slice_head(n=5)

#creating a binary variable
enrol_1 <- enrol_1 %>% 
  mutate(age_group=ifelse(age<28, 1,2))

#checking the new variable created
enrol_1 %>% 
  select(age, age_group) %>%  #focusing only on the two variables of interest
  slice_head(n=5)

#creating a variable with more than on variable on condition using the dollar sign instead of mutate
enrol_1$less30_married <- ifelse(enrol_1$age<30 & enrol_1$marital==1,1,0)

#checking the new variable created
enrol_1 %>% 
  select(age, marital,less30_married) %>%  #focusing only on the two variables of interest
  slice_head(n=5)

#Using case_when
enrol_1 <- enrol_1 %>% 
  mutate(age_group2=case_when(
    age<20 ~"<20 years",
    age>=20 & age<=29 ~"20-29 years",
    age>=30 ~">=30 years"
  ))

#checking the new variable created
enrol_1 %>% 
  select(age, age_group2) %>%  #focusing only on the two variables of interest
  slice_head(n=5)

tabyl(enrol_1$age_group2)

#using the cut() function
enrol_1 <- enrol_1 %>% 
  mutate(age_group3=cut(age,
                        breaks=c(-Inf,19,29,Inf),# neg inf tells r to include all the possible lower and likewise for +inf
                        labels= c("<20 years", "20-29 years", ">=30 years"),
                        right=TRUE)) #this means from the right, the upper value will the included in the interval

#checking the new variable created
enrol_1 %>% 
  select(age, age_group3) %>%  #focusing only on the two variables of interest
  slice_head(n=5)

###Creating a log transformed variable
enrol_1 <- enrol_1 %>% 
  mutate(age_log=log(age))

#checking the new variable created
enrol_1 %>% 
  select(age, age_log) %>%  #focusing only on the two variables of interest
  slice_head(n=5)

hist(enrol_1$age)
hist(enrol_1$age_log) # the transformed variabe was not necessary as it made the data skewed

###Recoding a variable#####
glimpse(enrol_1)

enrol_1 <- enrol_1 %>% 
  mutate(age_group=recode(age_group, "1"="<28 years", "2"=">=28 years"))

tabyl(enrol_1$age_group)

####Labelling thevariables####
library(Hmisc) #used for labeling variables

label(enrol_1$age_group) <- "Age group in years"
label(enrol_1$age_log) <- "Log_transformed age in years"

###Working in dates##########

#can tel your time or date of the day using R
Sys.timezone()
Sys.Date()
Sys.time()

head(enrol_1)
glimpse(enrol_1)

#creating a new variable date_new directly (without using mutate)
enrol_1$date_new <- as.Date("01-04-2004") #1st April 2004
#checking the new variable created
enrol_1 %>% 
  select(idno,date_vis, date_new) %>%  #focusing only on the two variables of interest
  head(10)

glimpse(enrol_1$date_new)

enrol_1$date_diff <- enrol_1$date_new -enrol_1$date_vis

#checking the new variable created
enrol_1 %>% 
  select(date_vis, date_new, date_diff) %>%  #focusing only on the two variables of interest
  head(10)

library(lubridate) # helps to manipulate dates within R

###import data
lab_csv <- read.csv("lab.csv")
glimpse(lab_csv)

lab_csv <- lab_csv %>% 
  mutate(date_sample2= ymd(date_sample)) #ymd stands for year month date
glimpse(lab_csv)
head(lab_csv)

#extracting month and year separately
lab_csv <- lab_csv %>% 
  mutate(mthsm=month(date_sample2), daysm=day(date_sample2), yearsm=year(date_sample2))
head(lab_csv)

#combining day, month and year into date variable using the make_date()
lab_csv <- lab_csv %>% 
  mutate(fulldate=make_date(yearsm,mthsm,daysm))
head(lab_csv)

###Renaming variables#####
enrol_1 <- enrol_1 %>% 
  rename(agerec=age, educrec=educ)
head(enrol_1)

#arranging the df by agerec. its for sorting
enrol_1 %>% arrange(agerec)
