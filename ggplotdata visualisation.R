
######GGPLOT#########

#clearing the workspace
cat("\014")        # Clear console
rm(list = ls())    # Clear environment (all objects)
graphics.off()     # Close all open plots


#setting wte working directory
getwd()
setwd("C:/Users/LENOVO/Desktop/R basics training/datasets")

#installing packages
# install.packages("tidyverse")
# install.packages("rio")
#install.packages("pacman")

pacman::p_load(
  tidyverse, #for data manupulation and visualisation, dplyr,ggplot, lubridate
  rio, #data import/export
  janitor, #tabulating categorical variables
  forcats #for factor variables
  )
#loading

# #loading the neccesary libaries
# library(tidyverse)
# library(ggplot2)# visualisation
# library(rio) #data import/export
# library(dplyr) #data manupulation

######Learning outcomes###############
#produce bar plots, histograms, scatterplots, and boxplots o appropriately present different data types
#interprete the output of your plots
#customise the themes, color and other plot attributes


##importing the babies data
#babies_df <- rio::import("C:/Users/LENOVO/Desktop/R basics training/datasets/Babies.dta")
babies_df <- rio::import("Babies.dta")

#exploring the data
head(babies_df)

#dim
dim(babies_df)

#str of the data
str(babies_df) 
glimpse(babies_df)

##Note: please make sure the categorical variables are in form of a factor

babies_df %>% #keyboard shortcut Ctrl+Shift+M for pipe operator
  tabyl(hyp)

#recording hypertension and sex variable varaible
#1-male, 2=female
#1=hypertensive,2 =non hypertensive

babies_df <- babies_df %>% 
  mutate(
    sex= dplyr::recode(sex,"1"="Male","2"="Female"),
    hyp=dplyr::recode(hyp,"1"= "Hypertensive",  "2"= "Non hypertensive"),
    #making sex and hyp factors
    sex=as.factor(sex),
    hyp=as.factor(hyp)
  )

#checking for the changes
babies_df %>% 
  select(hyp,sex) %>% 
  head()

taby

babies_df %>%tabyl(hyp)

#str(babies_df$hyp)

babies_df %>% 
  tabyl(hyp)

babies_df %>% tabyl(sex)

#setting it as a factor
babies_df$sex <- as.factor(babies_df$sex)
str(babies_df$sex)

#checking for missing values
any(is.na(babies_df))

###visualising using ggplot#####
ggplot(babies_df,aes(x=hyp))

###Visualising a categorical variable

#Note that “aesthetic” here refers to the data being plotted in geoms/shapes 

# shape = Display a point with geom_point() as a dot, star, triangle, or square…
# fill = The interior color (e.g. of a bar or boxplot)
# color = The exterior line of a bar, boxplot, etc., or the point color if using geom_point()
# size = Size (e.g. line thickness, point size)
# alpha = Transparency (1 = opaque, 0 = invisible)
# binwidth = Width of histogram bins
# width = Width of “bar plot” columns
# linetype = Line type (e.g. solid, dashed, dotted)

######Bar chat 1######
##:: this helps to know where the package is coming from

babies_df %>% 
  ggplot2::ggplot(aes(x=hyp))+
  geom_bar()

#or
ggplot(babies_df,aes(x=hyp))+
  geom_bar()

ggplot(babies_df,aes(x=hyp, fill = hyp))+
  geom_bar()


#or
ggplot(babies_df,aes(x=hyp, fill = hyp))+
  geom_bar()+
  theme(legend.position = "none") # this removes the legend

###################################################################
# reorder the bars based on their frequencies 
# step1; transform the variable into a factor 
# step2; reorder the levels of that factor 

class(babies_df$hyp) ## hyp is already a factor 

# Reorder the bars using fct_infreq(f, w=NULL) function  in the forcats packages 

babies_df %>% 
  ggplot2::ggplot(aes(x=forcats::fct_infreq(hyp), fill = hyp))+
  geom_bar()+
  labs(
    x= "Hypertension status",
    y = "Frequency",
    title = "Hypertesion status"
  )

#Qn. how can we add the counts or proportions on the bars?

##counts
babies_df %>% 
  ggplot2::ggplot(aes(x=forcats::fct_infreq(hyp), fill = hyp))+
  geom_bar()+
  labs(
    x= "Hypertension status",
    y = "Frequency"
  )+
  #this adds counts/percents on the bars
  geom_text(
    stat = "count",
    aes(label = after_stat(count)),
    position = position_stack(vjust = 0.5)
  )

##proportions
babies_df %>% 
  ggplot2::ggplot(aes(x=forcats::fct_infreq(hyp), fill = hyp))+
  geom_bar()+
  labs(
    x= "Hypertension status",
    y = "Frequency"
  )+
  geom_text(
    stat = "count",
    aes(label = scales::percent(after_stat(count/sum(count)))),
    position = position_fill(vjust = 0.5)
  )

##Bar chat 2: adding percentage on y axis
ggplot(babies_df,aes(x=hyp,fill=hyp))+
  geom_bar(aes(y=after_stat(count)/sum(after_stat(count))))+
  labs(
    x= "Hypertension status", #plot1
    y = "Proportions")



##Bar chat 3: adding percentage and adding labels on y axis
ggplot(babies_df,aes(x=hyp))+
  geom_bar(aes(y=after_stat(count)/sum(after_stat(count))))+
  xlab("Hypertension status")+
  ylab("Percent (%)")#chart2
#saving
ggsave("C:/Users/LENOVO/Desktop/R basics training/plots/ bar.png")
  
##Bar chat 3: adding adding labels using the labs()
ggplot(babies_df,aes(x=hyp))+
  geom_bar()+
  labs(x="Hypertension status", y="Number of participants")

##Bar chat 3: having colored bars using fill within aes()
ggplot(babies_df,aes(x=hyp, fill = hyp))+
  geom_bar()+
  labs(x="Hypertension status", y="Number of participants",
       title = "Hypertension status")

##Bar chat 4: stratified by a group variable
ggplot(babies_df,aes(x=hyp, fill = hyp))+
  geom_bar()+
  facet_wrap(~sex)+ # this stratifies the plot by sex
  labs(x="Hypertension status", y="Number of participants")+
  theme(legend.position = "none")+
  geom_text(
    stat = "count",
    aes(label = after_stat(count)),
    position = position_stack(vjust = 0.5)
  )


##Bar chat 5: stratified by a group variable using the facet_wrap()
ggplot(babies_df,aes(x=hyp, fill = hyp))+
  geom_bar()+
  facet_wrap(~sex)+
  labs(fill="Hypertension" )+
  theme(legend.position = "top")
  xlab("Hypertension status")+
  ylab("Number of participants")

  ##Bar chat 6: horizontal bar plots using the coord_flip()
  ggplot(babies_df,aes(x=hyp, fill = hyp))+
    geom_bar()+
    coord_flip()+
    #facet_wrap(~sex)+
    labs(fill="Hypertension" )+
    theme(legend.position = "top")+
    xlab("")+
    ylab("Number of participants")
  
  ##Bar chat 6:stacked barplot
  ggplot(babies_df,aes(x=hyp, fill = sex))+
    geom_bar(colour = "black")+
    labs(fill="" )+
    theme(legend.position = "top")+
    xlab("")+
    ylab("Number of participants")
  ##Bar chat 7:stacked barplot on side bars
  ggplot(babies_df,aes(x=hyp, fill = sex))+
    geom_bar(position = position_dodge())+
    labs(fill="" )+
    theme(legend.position = "top")+
    xlab("")+
    ylab("Number of participants")
  #saving plot
  ggsave("C:/Users/LENOVO/Desktop/R basics training/plots/stacked barchart.png")
  
# ###adding the border to the plot: use them and specify panel.border
# colour = "black" → makes the border visible
# fill = NA → ensures the border doesn’t cover the background
# linewidth = 1 → controls thickness
  
  ##Bar chat 7:stacked barplot on side bars
ggplot(babies_df,aes(x=hyp, fill = sex))+
  geom_bar(position = position_dodge())+
  labs(fill="" )+
  theme(legend.position = "top",
        panel.border = element_rect(colour = "black", fill = NA, linewidth = 1),
        plot.background = element_rect(colour = "white", fill = NA, linewidth = 2)
        )+
  xlab("")+
  ylab("Number of participants")
#saving plot
ggsave("C:/Users/LENOVO/Desktop/R basics training/plots/stacked barchart1.png")

#assignment: try adding numbers in the bar/ top

#################################################################################

## Visualising distribution for a numerical variable 
# use a histogram 

# visualize the distribution of birth weight 
# the histogram divides the x variable into equally spaced bins and
# uses the height of the  bars to display the no pf observations that fall with in each bin 
# the bin width determines the shape of the distribution 

  
####HISTOGRAM####
# we use geom_histogram() function
ggplot(babies_df, aes(x=bweight))+
    geom_histogram()+
    xlab("birth weight in grams")+
    ylab("Number of participants")

# we use geom_histogram() function
ggplot(babies_df, aes(x=bweight))+
  geom_histogram(binwidth = 2000)+
  xlab("")+
  ylab("Number of participants")
# Here we have only 4 bins with bin size of 1000g
# here we see that most of the babies have bithweight between 2000 and 4000


##hits1: adding a title
ggplot(babies_df, aes(x=bweight))+
  geom_histogram()+
  labs(title = "Fig 1. Histogram for birth weight",
       y="Number of participants",
       x="Birthweight (grams)")
#checking for missing values
any(is.na(babies_df))

##hits2: adding the normal curve using the stat_function()
ggplot(babies_df, aes(x=bweight))+
  geom_histogram(aes(y=..density..), bins = 12, colour="red", fill="skyblue")+
  # adding a normal curve
  stat_function(fun = dnorm, args = list(mean=mean(babies_df$bweight, na.rm = TRUE), sd=sd(babies_df$bweight, na.rm = TRUE)),
                color="blue", linewidth=2)+
  labs(title = "Fig 1. Histogram for birth weight",y="Density",x="Birthweight (grams)")

###Qn1: what can we conclude about the the distribution of birthweight? 
### Qn2: what is the difference between "color" and "fill" arguments??
# Qn3: Which aesthetic (color, fill) is more useful for changing the colour of the bars 


# color = red shades the outerline of the bars as black
# fills- colours the inside of the bars with the white colour

# we can also plot an emperical cumulative distribution curve using the stat_ecdf
ggplot(babies_df, aes(x=bweight))+
  stat_ecdf(colour = "skyblue")


###3. Frequency density- alternative to a histogram: 
#here we use the geom_density()
## Smoothed version of the histogram 
## Imagine a histogram as a set of wooden blocks
# Drop a cooked spaghetti over the blocks
# the shape the spaghetti will take over the blocks cn be thought of as the frequency density plot 


ggplot(babies_df,aes(x=bweight))+
  geom_density()


# Alternative: plot distribution of body mass for each species using density plot
ggplot(babies_df, aes(x=bweight, colour = hyp))+
  # customise the thickness of the lines using the linewidth argument 
  geom_density(linewidth = 0.75)

# Map the sex to both colour and fill aesthetics and use alpha to add transparency 
ggplot(babies_df, aes(x=bweight, colour = sex, fill = sex))+
  geom_density(linewidth = 0.75,alpha= 0.5) #alpha is for plot transparency

# here the colour of the density plots vary based on the sex

# histogram
ggplot(babies_df,aes(x = matage))+       # set data and axes
  geom_histogram(              # display histogram
    binwidth = 7,                # width of bins
    color = "red",               # bin line color
    fill = "blue",               # bin interior color
    alpha = 0.5,
    bins = 30)                 # bin transparency

##boxplot
ggplot(babies_df, aes(x=matage))+
  geom_boxplot( fill = "skyblue", color="red")

###############################################################################
######VISUALISING RELATIONSHIPS#######################
# need atleast two variables mapped to both x and Y aesthetics of the plot

## Two numerical variables 
# Use scatter plots: created using geom_point() and geom_smooth()

##scater1
ggplot(babies_df, aes(x=bweight, y=gestwks))+
  geom_point()

##scater11: adding size and color plus alpha for transparency
babies_df %>% 
ggplot(aes(x=bweight, y=gestwks))+
  geom_point(aes(size=sex, color=sex), alpha=0.5)

babies_df %>% 
  ggplot(aes(x=bweight, y=gestwks))+
  geom_point(aes(color=sex), alpha=0.5)


#Qn. What can we say about the relationship between gestational age and bweight?

##scater2: adding a line of fit using geom_smooth()
ggplot(babies_df, aes(x=bweight, y=gestwks))+
  geom_point()+
  geom_smooth()

##scater2: adding a line of fit using geom_smooth()
##scater2: adding a line of fit using geom_smooth()
ggplot(babies_df, aes(x=bweight, y=gestwks))+
  geom_point()+
  geom_smooth(method = "lm", se=FALSE, color="red")

ggplot(babies_df, aes(x=bweight, y=gestwks))+
  geom_point(aes(color=sex))+
  geom_smooth(method = "lm", se=FALSE, color="red")

ggplot(babies_df, aes(x=bweight, y=gestwks))+
  geom_point(shape = 13)+
  #dropping the Confidence interval around the line
  geom_smooth(se=FALSE)


## Three or more variables 
# Have more variables into a plot by mapping them to additional aesthetics 

# have scatter plots for body weight and gestational age and then stratify by sex and island 
ggplot(babies_df, aes(x=bweight, y = gestwks))+
  geom_point(aes(colour = sex, shape = sex))+
  geom_smooth(color="green")

###we can also use the facet_wrap() here
## changing the color of the points and the shape
# in R the inbuilt shapes are identified by numbers from 0-25,
#you chose your choice

ggplot(babies_df, aes(x=bweight, y=gestwks))+
  geom_point(color="blue", shape=15)+
  geom_smooth()+
  facet_wrap(~sex)+
  #adding labels
  labs(x= "Birth weight in grams", y="Gestational age in weeks")

ggplot(babies_df, aes(x=bweight, y=gestwks))+
  geom_point(color="blue", shape=15)+
  geom_smooth()+
  facet_wrap(~hyp)+
  #adding labels
  labs(x= "Birth weight in grams", y="Gestational age in weeks")

##
ggplot(babies_df, aes(x= bweight, y =gestwks,
                      color=sex, shape = sex))+
  geom_point( aes(color=sex, shape = sex))+
  geom_smooth(se=FALSE)+
  labs(color = "sex")+
  facet_wrap(~sex)

##
ggplot(babies_df, aes(x= bweight, y =gestwks,
                      color=sex, shape = sex))+
  geom_point()+
  geom_smooth(se=FALSE)+
  labs(color = "sex")+
  facet_wrap(~sex)


# Visualizing a numerical and categorical variable 
# Use side by side box plots 

# Box plot - visual which measures the measures of position (percentiles) 
#that describe the distribution 

# Lets plot the distribution of bweights by sex type

ggplot(babies_df, aes(x=sex, y =bweight ))+
  geom_boxplot()

#filling the color by sex
ggplot(babies_df, aes(x=sex, y =bweight, fill = sex ))+
  geom_boxplot()

#customising our own colors
ggplot(babies_df, aes(x=sex, y =bweight ))+
  geom_boxplot(fill="skyblue", color="blue")

# Alternative: plot distribution of bweights for sex using density plot
ggplot(babies_df, aes(x=bweight, colour = sex))+
  # customaise the thickness of the lines using the linewidth agrument 
  geom_density(linewidth=0.75)
#Capping method
#mIN= Q1-1.5*IQR
#max= Q3+1.5*IQR
babies_df %>% 
  group_by(sex) %>% 
  summary(median=median(bweight))
 
  summary(babies_df$bweight)
#################################

ggplot(babies_df, aes(x=bweight))+
  geom_boxplot(fill="blue")



#####how to save the plot
#we use the ggsave() function

#customising our own colors
ggplot(babies_df, aes(x=sex, y =bweight ))+
  geom_boxplot(fill="skyblue", color="blue")
#saving the plot
ggsave(filename = "C:/Users/LENOVO/Desktop/R basics training/plots/side by side boxplot.png")







