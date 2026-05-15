#### STEP 01 - Load Packages ####

library(tidyverse)
library(DataExplorer)
library(plotly)

#### STEP 02 - Load Dataset ####

student <- read.csv("student_data.csv")

#### STEP 03 - Dataset Inspection ####

dim(student)
glimpse(student)
summary(student)

#### STEP 04 - Checking whether there are "NA" values

is.na(student)        # True/False Output
sum(is.na(student))   # summation of NA values

#### STEP 05 - Checking whether there are duplicate values

duplicated(student)   # True/False Output
sum(duplicated(student))  # summation of duplicated values

#### STEP 06 - Choosing necessary continuous variables for the SLR

student1 <- student %>%
  select(traveltime, studytime, failures, famrel, freetime, goout,
         Dalc, Walc, health, absences, G1, G2, G3)

#### STEP 07 - "EDA" done through "DataExplorer" Package to identify correaltionship
#### among continuous variables

create_report(student1)

##----- Sorted out that G2 ~ G1, G3 ~ G1, G3 ~ G2 -----##

#### STEP 08 - Visualizations for G1, G2, G3 continuous variables

# step 7.1 - Distribution analysis through histograms

# G1 variable histogram

hg1 <- ggplot(student1,aes(x = G1))+
  geom_histogram(color = "purple")+
  ggtitle("Distribution of First Period Grades (G1)")

ggplotly(hg1)

# G2 variable histogram

hg2 <- ggplot(student1,aes(x = G2))+
  geom_histogram(color = "orange")+
  ggtitle("Distribution of Second Period Grades (G2)")

ggplotly(hg2)

# G3 variable histogram

hg3 <- ggplot(student1,aes(x = G3))+
  geom_histogram(color = "blue")+
  ggtitle("Distribution of Final Period Grades (G3)")

ggplotly(hg3)

# step 7.2 - Outlier analysis through boxplots

# G1 variable Boxplot

bg1 <- ggplot(student1, aes(y=G1))+
  geom_boxplot(color = "limegreen")+
  ggtitle("Spread of First Period Grades (G1)")

ggplotly(bg1) 

# G2 variable Boxplot

bg2 <- ggplot(student1, aes(y=G2))+
  geom_boxplot(color = "yellow")+
  ggtitle("Spread of Second Period Grades (G2)")

ggplotly(bg2) 

# G3 variable Boxplot

bg3 <- ggplot(student1, aes(y=G3))+
  geom_boxplot(color = "red")+
  ggtitle("Spread of Final Period Grades (G3)")

ggplotly(bg3) 

#### STEP 09 - Modeling/Predicting G1, G2, G3 variables (Simple Linear Regression)

## -- Model 1 = G2 ~ G1 SLR

model_1 <- lm(G2~G1, data = student1)

summary(model_1)

# plot scattor plot & regression line

plot1 <- ggplot(student1, aes(x = G1, y =  G2))+
  geom_point(color = "steelblue")+
  geom_smooth(method = "lm",color = "red")+
  ggtitle("Simple Linear Regression: Grade 1 ~ Grade 2")

ggplotly(plot1)

# calculating a prediction

predict(model_1, newdata = data.frame(G1 = 3))

## -- Model 2 = G3 ~ G1 SLR

model_2 <- lm(G3~G1, data = student1)

summary(model_2)

# plot scattor plot & regression line

plot2 <- ggplot(student1, aes(x = G1, y =  G3))+
  geom_point(color = "steelblue")+
  geom_smooth(method = "lm",color = "red")+
  ggtitle("Simple Linear Regression: Grade 1 ~ Grade 3")

ggplotly(plot2)

# calculating a prediction

predict(model_2, newdata = data.frame(G1 = 5))

## -- Model 3 = G3 ~ G2 SLR

model_3 <- lm(G3~G2, data = student1)

summary(model_3)

# plot scattor plot & regression line

plot3 <- ggplot(student1, aes(x = G2, y =  G3))+
  geom_point(color = "steelblue")+
  geom_smooth(method = "lm",color = "red")+
  ggtitle("Simple Linear Regression: Grade 2 ~ Grade 3")

ggplotly(plot3)

# calculating a prediction

predict(model_3, newdata = data.frame(G2 = 11))

#### STEP 09 - Making a CSV File by importing G1, G2, G3 variables from student1

slr_student <- student %>%
  select(G1, G2, G3)

write.csv(slr_student, "SLR student(cleaned).csv")