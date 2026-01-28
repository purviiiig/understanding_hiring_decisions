#BA With R Project

#Part 1. Cleaning the Data

##### Clear memory
rm(list=ls())

#setwd("C:/Users/Admin/Documents/Spring 2025/BA with R/Project")

##### Install and load required packages
#install.packages("dplyr")
#install.packages("data.table")
#install.packages("tidyverse)
library(dplyr)
library(data.table)
library(tidyverse)

data <- fread("AI_Resume_Screening.csv", 
              sep = ",", 
              na.strings = c("#####", "", "NA"), header = TRUE,
              stringsAsFactors = FALSE)


#Dropping non-predictive columns like Resume_ID & Name. 
data <- select(data, -Resume_ID, -Name,)
data$`AI Score (0-100)`<- NULL

#Converting "Recruiter Decision" column into Binary Variables. 
data$`Recruiter Decision` <- ifelse(data$`Recruiter Decision`=='Hire',1,0)


#Education column
#Step 1: Combine degrees into broader categories
data$Education <- ifelse(data$Education %in% c("B.Sc", "B.Tech"), 
                         "Undergrad",
                         ifelse(data$Education %in% c("M.Tech", "MBA"), 
                                "Masters", 
                                data$Education))  # Keep PhD and others unchanged

#Step 2: Convert to factor
data$Education <- as.factor(data$Education)
data$Education <- factor(data$Education, 
                         levels = c("Undergrad", "Masters", "PhD"), 
                         ordered = TRUE)

#Step 3: One-hot encode (no intercept)
education_dummies <- model.matrix(~ Education - 1, data = data)

#Step 4: Add dummies to the original data
data <- cbind(data, education_dummies)

#Dropping Education column. 
data <- select(data, -Education)

#Modifying certifications
#Converting "Certifications" column into Binary Variables. 
data$Certifications <- ifelse(data$Certifications=='None',0,1)

#Modifying Skills into broader category
# Replace missing values in Skills with empty string
data$Skills[is.na(data$Skills)] <- ""

# Programming Skills
data$Skill_Programming <- as.integer(grepl("Python|Java(?!Script)|C\\+\\+", 
                                           data$Skills, ignore.case = TRUE, perl = TRUE))

# Data Skills (only SQL found)
data$Skill_Data <- as.integer(grepl("SQL", data$Skills, ignore.case = TRUE))

# Machine Learning / AI
data$Skill_ML <- as.integer(grepl("Machine Learning|Deep Learning|TensorFlow|Pytorch|NLP", 
                                  data$Skills, ignore.case = TRUE))

# Cybersecurity
data$Skill_Security <- as.integer(grepl("Ethical Hacking|Cybersecurity", 
                                        data$Skills, ignore.case = TRUE))

# Web / Front-End Development (only React found)
data$Skill_WebDev <- as.integer(grepl("React", data$Skills, ignore.case = TRUE))

#Dropping Skils column. 
data <- select(data, -Skills)

#Verification- Get sum of each Skill_ column
colSums(data[, grep("^Skill_", names(data)), with = FALSE])


#Modifying Job Roles
#Job role
setnames(data, "Job Role", "JobRole")

# Ensure Job Role is a factor
data$JobRole <- as.factor(data$JobRole)

# Create dummy variables, remove intercept
jobrole_dummies <- model.matrix(~ JobRole - 1, data = data)

# Optionally rename columns for clarity
colnames(jobrole_dummies) <- gsub("JobRole", "JobRole_", colnames(jobrole_dummies))

# Combine with original data
data <- cbind(data, jobrole_dummies)

#Dropping JobRole column. 
data <- select(data, -JobRole)

fwrite(data, "cleaned_resume_data.csv")

resume_data <- read.csv("cleaned_resume_data.csv", header = TRUE, stringsAsFactors = FALSE)
str(resume_data)


summary(resume_data)
#Part 3. [Classification] Decision Tree

#Experiment
library(rpart)
library(rpart.plot)  # For visualization

#Replace all non-alphanumeric characters with underscores in column names
names(data) <- gsub("[^A-Za-z0-9]", "_", names(data))

#the decision tree to drop AI score since AI score is the direct correlation
tree_model2 <- rpart(Recruiter_Decision ~ . - AI_Score__0_100_, 
                     data = data, 
                     method = "class", 
                     control = rpart.control(cp = 0.01, minsplit = 5))

rpart.plot(tree_model2, type = 2, extra = 104, fallen.leaves = TRUE)

#Part 4. [Classification] Logistic Regression

