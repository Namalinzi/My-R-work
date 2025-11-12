### Visualising distributions 
# Visualsing a distribution depends on the type of data
### Categorical and numerical 

# Categorical variable 
# use a bar plot

# heights of the bars- no of observations theta are in each x value or category 

# load library 
library(ggplot2)
library(tidyverse)

# use the babies data 
##:: this helps to know where the package is coming from
penguins <- palmerpenguins::penguins 
# plot a barplot for the distribution of the species 

penguins %>% 
  ggplot2::ggplot(mapping= aes(x=species))+
  geom_bar()

# reorder the bars based on their frequencies 
# step1; transform the variable into a factor 
# step2; reorder the levels of that factor 

class(penguins$species) ## species is already a factor 

# Reorder the bars using fct_infreq(f, w=NULL) function  in the forcats packages 

library(forcats)
penguins %>% 
  ggplot2::ggplot(mapping=aes(x=forcats::fct_infreq(species)))+
  geom_bar()+
  labs(
    x= "Species",
    y = "Frequency"
  )

## Visualisomg distribution for a numerical variable 
# use a histogram 

# visualise the distribution of body mass of the penguins 
# the histogram divides the x variable into equally spaced bins and
# uses the height of the  ars to display the no pf obsverations that fall with in each bi 
# the bin width determines the shape of the distribution 

penguins %>% 
  ggplot2::ggplot(mapping = aes(x= body_mass_g))+
  geom_histogram()

# in this histogram, the highest bin shows that 39 pengiuns 
# have body mass weight between 3500 and 3700 grams (bin width is 200grams)

penguins %>% 
  ggplot2::ggplot(mapping = aes(x= body_mass_g))+
  geom_histogram(binwidth = 2000)
# Here we have only 3 bins with bin size of 2000g
# here we see that over 270 pengiuns have body mass between 4000g and 6000g 

### Frequency density- alternative to a histogram 
## Smoothed version of the histogram 
## Imagine a histogram as a set of wooden blocks
# Drop a cooked spaghetti over the blocks
# the shape the spaghetti will take over the blocks cn be thought of as the ferquency density plot 

penguins %>% 
  ggplot2::ggplot(aes(x=body_mass_g))+
  geom_density()

## Excerise 

# Make a barplot of species of penguins, where you asign species to the y aesthetic 
# How different is this plot 

penguins %>% 
  ggplot2::ggplot(aes(y=species))+
  geom_bar()

# Qn2: Which aesthetic (color, fill) is more useful for changing the colour of the bars 

penguins %>% 
  ggplot2::ggplot(aes(x=species))+
  geom_bar(color= "red")

# Here aesthetic color = red shades the outline of the bars as red 

penguins %>% 
  ggplot2::ggplot(aes(x=species))+
  geom_bar(fill= "red")

# fills- colours the indise of the bars with the red colour 

## Qn3: What does the bin aurgment in the geom_histogram() do? 
?geom_histogram

# bin aurgment specifies the number of bins . default is 30 

penguins %>% 
  ggplot2::ggplot(mapping = aes(x= body_mass_g))+
  geom_histogram(bins = 5)

## Qn4: Make a histogram of the carat variable in the diamonds dataset
##that is available when you load the tidyverse package. 
## Experiment with different binwidths. 
## What binwidth reveals the most interesting patterns?

# load the diamonds dataset 
diamonds <- diamonds
str(diamonds)

# Histogram for the carart variable
diamonds %>% 
  ggplot2::ggplot(aes(x=carat))+
  geom_histogram()

# Experiment with different binwidths. tried 5,1,0.5, 0.2 
diamonds %>% 
  ggplot2::ggplot(aes(x=carat))+
  geom_histogram(binwidth = 0.2)


### Visualizing relationships 
# need atleast two variables mapped to both x and Y aesthetics of the plot

# Visualizing a numerical and categorical variable 
# Use side by side box plots 

# Box plot - visual which measures the measures of position (percentiles) that describe the distribtion 

# Lets plot the distribution of body mass by species type

penguins %>% 
  ggplot2::ggplot(aes(x=species, y =body_mass_g ))+
  geom_boxplot()

# Alternative: plot distribution of body mass for each species using density plot
penguins %>% 
  ggplot2::ggplot(aes(x=body_mass_g, colour = species))+
  # customaise the thickness of the lines using the linewidth agrument 
  geom_density(linewidth = 0.75)

# Mapp the species to both colour and fill aesthetics and use alpha to add transparency 
penguins %>% 
  ggplot2::ggplot(aes(x=body_mass_g, colour = "species", fill = species))+
  geom_density(linewidth = 0.25,alpha= 0.5)

# here the colour of the density plots vary based on the species 

# Two categorical variables 
# Use  the stacked bar plots 

# Relationship between island and species.
# visualise the distribution of species within each island 

penguins %>% 
  ggplot2::ggplot(aes(x=island, fill = species))+
  geom_bar()

# The plot above show the frequencies of each species of penguins on each island 
# We dont know the percentages,
# we change the y axis to proportion using poistion =fill 
penguins %>% 
  ggplot2::ggplot(aes(x=island, fill = species))+
  geom_bar(position = "fill")

## Two numerical variables 
# Use scatter plots: created usiing geom_point() and geom_smooth()

# Relation between body mass and filpper length 
penguins %>% 
  ggplot2::ggplot(aes(x=flipper_length_mm, y = body_mass_g))+
  geom_point()+
  geom_smooth()

## Three or more variables 
# Have more variables into a plot by mapping them to additional aesthetics 

# have scatter plots for body mass and flipper length and then stratify by species and island 
penguins %>% 
  ggplot2::ggplot(aes(x=flipper_length_mm, y = body_mass_g))+
  geom_point(aes(colour = species, shape = island))

# Can use facet_wrap() to avoid adding too many aesthetics 

penguins %>% 
  ggplot2::ggplot(aes(x=flipper_length_mm, y = body_mass_g))+
  geom_point(aes(colour = species,shape = species))+
  facet_wrap(~island)

# Exercise 
# Use the mpg dataset - contains 234 observations and 38 car models

mpg <- ggplot2::mpg
glimpse(mpg)

# Make a  scatterplot of hwy Vs. displ

mpg %>% 
  ggplot2::ggplot(aes(x=displ, y= hwy))+
  geom_point()

# Map a third  numerical variable to color 
mpg %>% 
  ggplot2::ggplot(aes(x=displ, y= hwy))+
  geom_point(aes(color= cyl))

# Map a third  numerical variable to size 
mpg %>% 
  ggplot2::ggplot(aes(x=displ, y= hwy))+
  geom_point(aes(size= cyl))

# Map a third  numerical variable to  both size and colour  
mpg %>% 
  ggplot2::ggplot(aes(x=displ, y= hwy))+
  geom_point(aes(size= cyl, color =cyl))

# Map a third  numerical variable to  both size and colour  
mpg %>% 
  ggplot2::ggplot(aes(x=displ, y= hwy))+
  geom_point(aes(shape= cyl))
# cant map a contionous variable to shape 

# Qn3. What happens if you map a third variable to linewidth 
# Map a third  numerical variable to  both size and colour  
mpg %>% 
  ggplot2::ggplot(aes(x=displ, y= hwy))+
  geom_point(aes(linewidth= cyl))
# line width is not an aesthetics for geom_point()
# in the scatter plot , it was ignored 

# Qn4. What happens if you map the same variable to multiple aesthetics?
# Map a third  numerical variable to  both size and colour  
mpg %>% 
  ggplot2::ggplot(aes(x=displ, y= hwy))+
  geom_point(aes(size= cyl, color =cyl))

# Qn5. scatterplot of bill depth vs bill length 

penguins%>% 
  ggplot2::ggplot(aes(x=bill_depth_mm, y=bill_length_mm))+
  geom_point()+
  geom_smooth()

# colour the points by species 
penguins%>% 
  ggplot2::ggplot(aes(x=bill_depth_mm, 
                      y=bill_length_mm))+
  geom_point(aes(color = species))+
  geom_smooth(aes(color = species))

# facet by species 
penguins%>% 
  ggplot2::ggplot(aes(x=bill_depth_mm, 
                      y=bill_length_mm))+
  geom_point()+
  facet_wrap(~species)

# why do we have separate legends for the following plots
penguins %>% 
  ggplot2::ggplot(aes(x= bill_length_mm, y =bill_depth_mm,
                  color=species, shape = species))+
  geom_point()+
  labs(color = "species")

# Create the following stacked bar plots 
penguins %>% 
  ggplot2::ggplot(aes(x=island,fill = species))+
  geom_bar(position = "fill")
# Gives the proportion of each species in each island 
# Qn: whats the proportion of each species at each of the island 

penguins %>% 
  ggplot2::ggplot(aes(x=species,fill = island))+
  geom_bar(position = "fill")
