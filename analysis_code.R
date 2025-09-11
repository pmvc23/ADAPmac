---
  title: "ADA lab1"
author: "Peter McCarthy"
date: "`r Sys.Date()`"
output: html_document
---
  
  ```{r setup, include=FALSE}
knitr::opts_chunk$set(echo = TRUE)
```

# reading the date
```{r}
lab1csv <-read.csv("https://github.com/kijohnson/Advanced-Data-Analysis/raw/refs/heads/main/Class%201%20Survey%20Fall%202025%202.csv")
```
#2 A. Number of observations
```{r}
dim(lab1csv)
```
#3 renaming the variables
```{r}
lab1csv<-lab1csv %>%
  rename_with(~ c("id", "like_cats", "like_dogs", "have_desert", "slogan", "fav_day",
                  "larkORowl", "fav_food", "fav_drink", "fav_season", "fav_month",
                  "hobby", "program", "specialization", "stat_software", "R_exp",
                  "coding_comfort", "coding_length", "top_three", "public_health_interest",
                  "fav_num", "bday", "bmonth", "country", "state", "city",
                  "highest_educ_level"),
              .cols = 1:27)
names(lab1csv)
```
#4 Code to determine and display the number of factor , integer, numerical and character variables
```{r}
sapply(lab1csv, summary)
```
#5a. Check the bday and bmonth variables for unusual or missing values
```{r}
table(lab1csv$bday, useNA = "ifany")
table(lab1csv$bmonth, useNA = "ifany")
```
#5b.
```{r}
lab1csv$bday <- as.numeric(lab1csv$bday)
lab1csv$bmonth <- as.numeric(lab1csv$bmonth)

# 5b. Replace unusual values with NA
# (days must be 1–31, months must be 1–12)
lab1csv$bday[lab1csv$bday < 1 | lab1csv$bday > 31] <- NA
lab1csv$bmonth[lab1csv$bmonth < 1 | lab1csv$bmonth > 12] <- NA
```
#5c finding median birthday and month
```{r}
median(lab1csv$bday, na.rm = TRUE)
median(lab1csv$bmonth, na.rm = TRUE)
```
#6a. Creating new variable called bseason
```{r}
# 6a. Create a new variable bseason
lab1csv$bseason <- with(lab1csv, ifelse(bmonth %in% c(12, 1, 2), "Winter",
                                        ifelse(bmonth %in% c(3, 4, 5), "Spring",
                                               ifelse(bmonth %in% c(6, 7, 8), "Summer",
                                                      ifelse(bmonth %in% c(9, 10, 11), "Fall", NA)))))

```
#6b
```{r}
# 6b. Cross-tabulation to check coding
table(lab1csv$bmonth, lab1csv$bseason)

```
#6c.Summarize- Count how many classmates were born in each season
```{r}
season_counts <- addmargins(table(lab1csv$bseason))
season_counts
```
#7
```{r}
# 7. My Question:
# Which birth month is the most common among my classmates?

# Step 1: Create a frequency table of bmonth
month_counts <- table(lab1csv$bmonth)

# Step 2: Find the month with the maximum count
most_common_month <- names(which.max(month_counts))
most_common_month_count <- max(month_counts)

# Step 3: Print results
month_counts
most_common_month
most_common_month_count

```
#January- 3 students, 
#October - 5 students,(The most common birth month with 5 students)
#November - 4 students

write.csv(lab1csv,"/Users/pmac/Desktop/Gitdemov2/class1_survey.csv", row.names = FALSE, na = "")

