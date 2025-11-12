
# Chapter 3: Data transformation 
# Why data transformation 
# - Prepare data  in the needed form for data visualization 
# - Create new variables 
# - Make summaries to answer questions 
# - Rename variables 
# - Reorder the observations 

# Main package for data transformation is dplyr, tidyverse
# Goal: Learn the key tools for transforming a dataframe 

# What to cover in this chapter:  
# Data transformation functions that operate on
# -  Rows of the dataframe 
# -  Columns of the dataframe 
# -  pipe operator - tools used to combine verbs 
# -  Working with groups 
# -  Case studies that show how the functions work 

# Dataset to be used: flights from nycflights13 package

# Load libraries 

library(nycflights13)#for the flight dataset
library(tidyverse)

# recommended syntax: 
# packagename::functionname()

# Get the flights dataset from the nycflights package
flights <-flights

# Brief description of flights data 
# tibble- special type of dataframe 
# tibble differ from dataframes in the way they print 
# tibble prints/ displays the first few rows and 
# columns that fit on one screen

# View the data 
view(flights)

glimpse(flights) # able to see the datatype for each variable names 
# <int> - integer
# <dbl> - double (real numbers)
# <chr> - character (strings)
# <dttm>- date-time 
# Operation performed on the columns depends heavily on the data type 

##### dplyr basics 
# primary dplyr verbs (functions)
# what they have in common 
# - 1st argument is always a dataframe 
# - Subsequent arguments - describe the columns to operate on using the variable names (without quotes)
# - Output is always a new dataframe 

# Note: we can combine multiple verbs using the pipe operator 

# dplyr's verbs are organised into 4 groups based on what they operate on: 
#- rows, columns, groups or tables 
#- For tables, we use the join verbs (presented in chapter19)

### Rows 
## Verbs: filter()- changes the present rows without changing their order 
### arrange() - changes the order of the rows 
## Filter and arrange - columns are unchanged 

### Filter()
# Keeps rows based on the values of the columns 
# 1st argument; dataframe 
# Subsequent argument: conditions that must be true to keep the row

# Example 
# Find all the flights that departed more than 120 minutes 
flights %>% 
  filter(dep_time > 120)

# Commonly used conditions (2nd agrument):
# - > (greater than)
# - >= (greater than or equal to)
# - < (less than)
# - <= (less than or equal to)
# == (equal to)
# != (not equal to)
# Combine multiple conditions with &( and)- check for both  condtions 
# with | to indicate "or" ( check for either condition)

# Exp2: Find flights that departed on January 1 
flights %>% 
  filter(month==1 & day==1)

# Find flights that departed in January or February

flights %>% 
  filter(month==1 | month==2)

# When combining or(|) and equal to (==) - use shortcut %in%
# keeps rows where the varible equals one of the vales on the right

flights %>% 
  filter(month %in% c(1,2))

# When we run filter(), dplyr executes the filtering operation  and creates a new data frame
# And also prints it, however, this is not saved , as the existing data frame is not modified 
# To save, we use the <- assignment operator 

jan1 <- flights %>% 
  filter(month==1 | month==2)

# Common mistakes when using filter()
# --- Using "=" instead of "==" when refering to equality 
# --- Using or instead of | 

#### arrange()

# changes the order of the rows depending on the value of the columns 

# Example 
flights %>% 
  arrange(year,month,day,dep_time)

# In this example, each column is used to arrange the data for flights 

# Use desc()
flights %>% 
  arrange(desc(dep_delay))
# Here we reorder the data based on the could in descending order
# Note: here the number of rows have not changed,
# we are only arranging the data and not filtering 

## distinct()
#  finds all the unique rows in the dataset 
flights %>% 
  distinct()

# find all unique origin and destination pairs 
flights %>% 
  distinct(origin,dest)

# the above doesnt keep the other columns when filtering  for unique rows 
# use .keep_all = TRUE option
flights %>% 
   dplyr::distinct(origin,dest,.keep_all = TRUE)

# number of occurrences 
flights %>% 
  count(origin,dest,sort=TRUE)

## Exercises 
# Use a single pipeline for each condition 
# Find all flights that meet the condition:

# Had an arrival delay of 2 or more hours
flights %>% 
 filter(arr_delay >= 120)

# Flew to Houston (IAH or HOU)

flights %>% 
  filter(dest %in% c("IAH", "HOU"))

# Were operated by United, American, or Delta
flights %>% 
  filter(carrier %in% c("UA", "AA", "DL"))

# Departed in summer (July, August, and September)
flights %>% 
  filter(month %in% c(7,8,9))

# Arrived more than two hours late but didn’t leave late
flights %>% 
  filter(arr_delay >= 120 & (dep_time==sched_dep_time))

flights %>% 
  filter(arr_delay >= 120 & dep_delay <=0)

## Sort flights to find the flights with the longest departure delays. 
## Find the flights that left earliest in the morning
flights %>% 
  arrange(desc(dep_delay)) %>% 
  arrange(sched_dep_time)

## Sort flights to find the fastest flights. 
## (Hint: Try including a math calculation inside of your function.)

flights %>% 
  mutate(speed = distance /(air_time / 60)) %>% 
  arrange(desc(speed))

# Was there a flight on every day of 2013?
flights %>% 
 distinct(year, month,day) %>% 
  nrow()

# Flights that travelled the farthest distance 
flights %>% 
  arrange(desc(distance)) %>% 
  relocate(distance)

# flights that travelled the shortest distance 
flights %>% 
  arrange(distance) %>% 
  relocate(distance)

## Columns 

# Four important verbs that affect the columns without 
# changing the rows  and these are:
# 1) mutate() - creates new columns that are derived from the existing columns 
# 2) select() - changes which columns are present 
# 3) rename() - changes the names of the columns 
# 4) relocate() - changes the positions of the columns 

# 1.1 mutate()
# Adds new columns that are calculated from existing columns

# Example 
# Calculate the new variables "gain" and "speed" 
## gain ----how much time a delayed flight made up in air
## speed ---- distance per time unit 

flights %>% 
  mutate(
    gain = dep_delay - arr_delay,
    speed = distance / air_time *60 
  )

# by default, mutate() adds new columns on the right hand side
# This is different to see whats happening with large datasets 
# use .before argument (to the function mutate) to add the new variables to the left hand side 
# use .before = 1 where 1 is the position of the column 
# telling r to place the new variable before the first column

flights %>% 
  mutate(
    gain = dep_delay - arr_delay,
    speed = distance / air_time *60,
    .before = 1
  )

# also use .after to add after a variable 
# Add the new variables after the 3rd variables 
# Here 3 stands for poistion 

flights %>% 
  mutate(
    gain = dep_delay - arr_delay,
    speed = distance / air_time *60,
    .after= 3
  )

# Also use variable names instead of position for both .after and .before

# Example
# We could add the new variables after variable day: 
flights %>% 
  mutate(
    gain = dep_delay - arr_delay,
    speed = distance / air_time *60,
    .after= day
  )

# Control which variables to keep using .keep argument 
# .keep ="used" specifies that only columns that were involved in the mutate() step
# shd be used 

# Example; Variables kept include: dep_delay, arr_delay, air_time,
# gain, hours, gain_per_hour

flights %>%  
  mutate(
    gain = dep_delay - arr_delay,
    hours = air_time / 60,
    gain_per_hour = gain / hours,
    .keep = "used"
  )
# The new variable names (gain, speed) are only printed but will not be stored in the dataframe 
# So, we need to assign the results of the computation of mutate 
# to either old variable name (flights) or new variables 

# 1.2) select()
# datasets normally have many variables 
# Can focus on the variables we are interested in 
# Use select to get a subset using operations based on the names of the variables

# Different ways to select variables from a dataset 
# 1) select columns by name 
# Examples 
flights %>% 
  select(year,month,day)

# select all columns  between year and day(inclusive)
flights %>% 
  select(year:day)

# Use indexing 
flights[,c(1:3)]

# Select all columns except those from year to day (inclusive)
flights %>% 
  select(!year:day)

# select all columns with characters 
flights %>% 
  select(where(is.character))

# this gives all the categorical variables in the data set 

## rename()
# use it when we want to rename a few variables 
# Syntax: new = old 

# Rename variable tailnum to tail_num 
flights %>% 
  select(tail_num = tailnum)

# for some inconsistencies in the named many columns, 
# Can use the janitor:: clean_names()- automated cleaning 

# relocate 
# Use relocate to move variables around 
# by default, reloacte moves variables to the front 

flights %>% 
  relocate(time_hour, air_time)
# this moves the two vars to the front 

# use .after or .before to specific where to move them to 
flights %>% 
  relocate(year:dep_time, .after = time_hour)

## Exercise
## Qn1) Compare dep_time, sched_dep_time and dep_delay 
# How would you expect those 3 numbers to be related 

## Qn2) Brainstorm as many ways as possible 
## to select dep_time, dep_delay, arr_time, and arr_delay from flights
flights %>% 
  select(dep_time, dep_delay, arr_time, arr_delay)

# select using helper "start_with"
flights %>% 
  dplyr::select(starts_with("dep")| starts_with("arr"))

# Qn3) What happens if you specify the name of the same variable multiple times in a select() call?
flights %>% 
  select(dep_time,dep_time)
# it ignores the multiple times and selects the variable only once 


# Qn4: What does the any_of() function do? Why might it be helpful in conjunction with this vector?

variables <- c("year", "month", "day", "dep_delay", "arr_delay")

# Use of all_of 
# Sometimes we have names of the variables in a vector 
# for instance vector "variables" above 
# to refer to these variables in the vector in the selecting function,
# use all_of()

# gives the missing variables in the vector for variable
# in addittion to those in the variable  vector

# Use any_of to allow missing variables:

flights %>% 
  select(any_of(variables))
flights %>% 
  select(all_of(variables))

# Qn5)
flights %>% 
  select(contains("TIME"))
# selectes all columns that contain the word TIME 

# Qn6)Rename air_time to air_time_min to indicate units of measurement and 
# move it to the beginning of the data frame

flights %>% 
  dplyr::rename(
    air_time_min = air_time
  ) %>% 
  dplyr::relocate(air_time_min)

# Qn 7 
flights |> 
  select(tailnum) |> 
  arrange(arr_delay)
# arr_delay is not selected 


#The pipe 
######################################
# Found in magrittr packages , part of the tidyverse package 
# 

# Use pipe to combine multiple verbs 
# Suppose we want to find the fastest flights to Houston's IAH airport 

# step1: We need to first select all the columns of interest: 
#----- for example, year, month, day, flight,carrier, dest, distance, air_time
# Use select()

# step2: The we filter planes that are going to Houston's IAH airport 
# use filter()

# Step3: Calculate the speed of each plane- using mutate()
# 
# Step4: Arrange the speed in descending order 

flights %>% 
  dplyr::select(year:day, carrier, flight, 
                dest, air_time,distance) %>% 
  filter(dest=="IAH") %>% 
  mutate(speed = distance / air_time *60, .before = 3) %>% 
  arrange(desc(speed))

# Incase we didnt have pipes 
# Could use many intermediate objects 
# for example 

flights1 <- filter(flights, dest == "IAH")
flights2 <- mutate(flights1, speed = distance / air_time * 60)
flights3 <- select(flights2, year:day, dep_time, carrier, flight, speed)
arrange(flights3, desc(speed))

# Pipe helps to produce data analysis code thats easier to write and read


# Groups 
#################################
# dplyr also has the ability to work with groups 
# Functions to work with groups 
# ---- group_by()
# ----- summarise()

# group_by()
# Use group_by to divide datasets into groups meaningful for the analysis 

# for example: group the data for flights by month 
flights %>% 
  dplyr::group_by(month)
 
# the output indicates that its grouped by month "Groups:month [12]"
# Means the subsequent operations will work by month 
# group_by adds the grouped feature to the dataframe - 
# this changes the way the subsequent verbs are applied to the data 

# summarise()
# summary is the most important grouped operation
# Use summarise() function to calaculate a single summary statistics for each group 
# the dataframe is being reduced to have a single row for each group 

# Ex: Compute the average departure delay by month 

flights %>% 
  group_by(month) %>% 
  summarise(
    avg_delay = mean(dep_delay,na.rm= TRUE)
  )

# We can have manay number of summaries in a single call to summarise 
# Add n(): returns the number of rows in each group 

flights %>% 
  group_by(month) %>% 
  summarise(
    avg_delay = mean(dep_delay,na.rm= TRUE),
    n= n()
  )

# Grouping by multiple columns 
# Create groups using morethan one variable 
# Make a group for each date 

daily <- flights %>% 
  group_by(year,month,day)

daily %>% 
  summarise(
    n=n()
  )

# Ungrouping 
# Some cases , we want to remove the grouping from a dataframe 
# use the ungroup() function 

daily %>% 
  ungroup()

# lets summarise the ungrouped data 
daily %>% 
  ungroup() %>% 
  summarise(
    avg_delay = mean(dep_delay,na.rm=TRUE),
    flights = n()
  )

# here the output is a single row because dplyr treats all the rows 
# ungrouped as belonging to one group 

