# DS6372 - Project 1 R Code
# Jacqueline Vu
# June 7th, 2026

library(readr)
HospitalDurations <- read_csv("SMU - M.S. Data Science/MSDS 6372 - Applied Statistics - Inference and Modeling/HospitalDurations.csv")
View(HospitalDurations)

dim(HospitalDurations) # 113 rows by 12 columns
str(HospitalDurations) # all numerical type variables

# check for missing values
library(naniar)
vis_miss(HospitalDurations) # no missing values in any of the variables

sum(duplicated(HospitalDurations)) # no duplicate rows present in the data

HospitalDurations$ID <- NULL # remove ID column

# EDA 1: Basic summary statistics of each variable
summary(HospitalDurations) # view the min, Q1, median, Q3, and max of each variable

library(GGally)
library(car)

ggpairs(data = HospitalDurations)

# EDA 2: Boxplots of each variable (each variable is numeric)
library(tidyverse)
HospitalDurations %>%
  select(where(is.numeric)) %>%
  pivot_longer(cols = everything(), names_to = "Variable", values_to = "Value") %>%
  ggplot(aes(x = Variable, y = Value)) +
  geom_boxplot(fill = "steelblue") +
  coord_flip() +
  theme_minimal() +
  labs(title = "Boxplots for All Variables") + 
  theme(plot.title = element_text(hjust = 0.5))
# right-skewed distribution for Routine culturing ratio (R Cul Rat), Number of beds (N Beds), Average Daily census (Avg Pat), and Number of nurses (Avg Nur)
# might have to perform a log transformation for the variables that have a right skewed distribution
# normal distribution for Region, Routine chest X-ray ratio (R CX-ray Rat), Available facilities (Pct Ser&Fac), Medical School Affiliation (Med Sc Aff), Length of Stay (Lgth of Sty), Infection risk (Inf Risk), and Age


# EDA 3: Interaction between infection risk and region (potential but never made it into the final model as we realized that the p-value is not significant)
ggplot(HospitalDurations, aes(x = `Inf Risk`, y = `Lgth of Sty`, color = factor(Region))) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "lm", se = FALSE) +
  scale_color_discrete(
    name = "Region",
    labels = c("NE", "NC", "S", "W")) +
  theme_minimal() +
  labs(title = "Interaction Between Infection Risk and Region",
       color = "Region", x = "Infection Risk", y = "Length of Stay") +
  theme(plot.title = element_text(hjust = 0.5))
# Region Code: 1 = NE, 2 = NC, 3 = S, 4 = W
# In W region, lower infection risk leads to less days spent in the hosital.
# In NE region, there's a higher risk of infection, which leads to more days spent in the hospital.
# However, length of day averages around 9 to 10 days between the 4 regions.

# EDA 4: Interaction Between the Percentage of Potential Services and Facilities and Medical School Affiliation
ggplot(HospitalDurations, aes(x = `Pct Ser&Fac`, y = `Lgth of Sty`, color = factor(`Med Sc Aff`)))+
  geom_point(alpha = 0.6) +
  geom_smooth(method = "lm", se = FALSE) +
  scale_color_discrete(
    name = "Med Sc Aff",
    labels = c("1 = Yes", "2 = No")) +
  theme_minimal() +
  labs(title = "Interaction Between the Percentage of Potential Services and Facilities \n and Whether Hospitals Have Medical School Affiliation or Not",
       x = "Percentage of Potential Services and Facilities",
       y = "Length of Stay (Days)",
       color = "Med Sc Aff") +
  theme(plot.title = element_text(hjust = 0.5))