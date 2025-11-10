install.packages(c("tidyverse", "ggplot2", "dplyr", "corrplot", "psych", "GGally"))
library(tidyverse)
library(ggplot2)
library(dplyr)
library(corrplot)
library(psych)
library(GGally)

students <- read_csv("D:/CHANDIGARH UNIVERSITY/1ST SEM/STATISTICAL TECHNIQUES USING R LAB/StudentsPerformance.csv")

glimpse(students)
head(students)


colnames(students) <- c("Gender", "Race", "ParentalEducation", "Lunch", 
                        "TestPrepCourse", "MathScore", "ReadingScore", "WritingScore")

# Create average score column
students <- students %>%
  mutate(AverageScore = (MathScore + ReadingScore + WritingScore)/3)


sum(is.na(students))


summary(students)
describe(students[,6:9])



ggplot(students, aes(x=MathScore, fill=Gender)) +
  geom_histogram(binwidth=5, color="black", alpha=0.7) +
  labs(title="Distribution of Math Scores by Gender", x="Math Score", y="Count") +
  theme_minimal()



ggplot(students, aes(x=Gender, y=AverageScore, fill=Gender)) +
  geom_boxplot() +
  labs(title="Average Scores by Gender", x="Gender", y="Average Score") +
  theme_minimal()



ggplot(students, aes(x=Lunch, y=AverageScore, fill=Lunch)) +
  geom_boxplot() +
  labs(title="Effect of Lunch Type on Performance", x="Lunch Type", y="Average Score") +
  theme_minimal()


ggplot(students, aes(x=TestPrepCourse, y=AverageScore, fill=TestPrepCourse)) +
  geom_boxplot() +
  labs(title="Impact of Test Preparation Course", x="Test Preparation", y="Average Score") +
  theme_minimal()



num_data <- students %>% select(MathScore, ReadingScore, WritingScore, AverageScore)
cor_matrix <- cor(num_data)

corrplot(cor_matrix, method="color", addCoef.col="black", tl.col="black",
         title="Correlation Between Scores", mar=c(0,0,2,0))




students$ParentalEducation <- as.factor(students$ParentalEducation)
students$TestPrepCourse <- as.factor(students$TestPrepCourse)
students$Gender <- as.factor(students$Gender)
students$Lunch <- as.factor(students$Lunch)

model <- lm(AverageScore ~ ParentalEducation + TestPrepCourse + Gender + Lunch, data = students)
summary(model)



ggpairs(num_data)


