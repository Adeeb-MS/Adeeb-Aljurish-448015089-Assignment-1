

#Student Name: Adeeb Aljurish – Student ID: 448015089

# Task 1(a)
a <- 0

if(a != 0){
  print(1/a)
} else{
  print("No reciprocal for 0.")
}

library(dslabs)
data(murders)
murder_rate <- murders$total / murders$population * 100000
murder_rate

ind <- which.min(murder_rate)
ind
murder_rate[ind]

if(murder_rate[ind] < 0.5){
  print(murders$state[ind])
} else{
  print("No state has murder rate that low")
}

# Task 1(b)
compute_s_n <- function(n){
  x <- 1:n
  sum(x)
}

compute_s_n(3)

for(i in 1:5){
  print(i)
}

m <- 25
s_n <- vector(length = m)
for(n in 1:m){
  s_n[n] <- compute_s_n(n)
}
s_n

n <- 1:m
plot(n, s_n)

# Task 1(c)

library(dslabs)
library(dplyr)

data(murders)
murders <- mutate(murders, rate = total / population * 100000)


murders |>
  select(state, region, rate) |>
  filter(rate <= 0.71)

# Task 1(d)
grades <- tibble(
  names = c("John", "Juan", "Jean", "Yao"),
  exam_1 = c(95, 80, 90, 85),
  exam_2 = c(90, 85, 85, 90)
)
grades

# Task 2: 
#install.packages("tidyverse", repos = "https://cloud.r-project.org")

library(tidyverse)
library(HistData)


# Task 2 Load and inspect the data
library(HistData)
data("GaltonFamilies")

dim(GaltonFamilies)
head(GaltonFamilies)

# Randomly select one child per family and gender
library(dplyr)
set.seed(1)

galton_heights <- GaltonFamilies |>
  group_by(family, gender) |>
  sample_n(1) |>
  ungroup()

# display first family
galton_heights |>
  filter(family == "001") |>
  select(family, father, mother, gender, childHeight)

# create daughters and sons 
daughters <- galton_heights |>
  filter(gender == "female")

sons <- galton_heights |>
  filter(gender == "male")

# mother and daughter heights

plot(daughters$mother, daughters$childHeight,
     xlab = "Mother height (inches)",
     ylab = "Daughter height (inches)",
     main = "Mothers and daughters",
     pch = 19, col = "green")

# mother and son heights


plot(sons$mother, sons$childHeight,
     xlab = "Mother height (inches)",
     ylab = "Son height (inches)",
     main = "Mothers and sons",
     pch = 19, col = "gray")

# father and daughter heights
plot(daughters$father, daughters$childHeight,
     xlab = "Father height (inches)",
     ylab = "Daughter height (inches)",
     main = "Fathers and daughters",
     pch = 19, col = "orange")

# father and son heights
plot(sons$father, sons$childHeight,
     xlab = "Father height (inches)",
     ylab = "Son height (inches)",
     main = "Fathers and sons",
     pch = 19, col = "black")

# Pearson correlation 
r_mother_daughter <- cor(daughters$mother, daughters$childHeight)
r_mother_daughter
r_mother_son <- cor(sons$mother, sons$childHeight)
r_mother_son
r_father_daughter <- cor(daughters$father, daughters$childHeight)
r_father_daughter
r_father_son <- cor(sons$father, sons$childHeight)
r_father_son

# Display correlations 
correlations <- data.frame(
  relationship = c("Mother-Daughter", "Mother-Son",
                   "Father-Daughter", "Father-Son"),
  correlation = c(r_mother_daughter, r_mother_son,
                  r_father_daughter, r_father_son)
)
correlations

