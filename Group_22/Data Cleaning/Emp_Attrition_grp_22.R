library(dplyr)
library(tidyr)
library(VIM)
library(caret)
library(data.table)
library(mice)


#Load employee dataset
emp <- read.csv(
  "C:/Users/MSI CYBORG/Documents/RStudio/EmpAtr.csv",
  header = TRUE,
  na = c("", "N/A")
)

#-------------------------------------------------------------------------------
# Data Cleaning Section
#-------------------------------------------------------------------------------

# Remove duplicate ID rows

emp_clean <- emp %>% 
  filter(!is.na(Employee.ID)) %>%
  filter(!duplicated(Employee.ID))

#-------------------------------------------------------------------------------

# Remove Outliers

#Identify columns which has outliers using boxplot

boxplot(emp$Age)                  # No
boxplot(emp$Years.at.Company)     #yes
boxplot(emp$Monthly.Income)       #yes
boxplot(emp$Number.of.Promotions) #No
boxplot(emp$Distance.from.Home)   #No
boxplot(emp$Number.of.Dependents) #No
boxplot(emp$Company.Tenure)       #No

#Create a function to remove outliers
remove_outliers <- function(df, col) {
  Q1 <- quantile(df[[col]], 0.25, na.rm=TRUE)
  Q3 <- quantile(df[[col]], 0.75, na.rm=TRUE)
  IQR_val <- Q3 - Q1
  lower <- Q1 - 1.5 * IQR_val
  upper <- Q3 + 1.5 * IQR_val
  df <- df %>% filter(df[[col]] >= lower & df[[col]] <= upper)
  return(df)
}

emp_clean <- emp_clean %>%
  remove_outliers("Years.at.Company") %>%
  remove_outliers("Monthly.Income")

#-------------------------------------------------------------------------------

# Clean Text Columns

clean_text <- function(x) {
  if (!is.character(x) && !is.factor(x)) return(x)
  x <- as.character(x)
  x <- trimws(x)
  x <- tolower(x)
  return(x)
}

#-------------------------------------------------------------------------------

# Columns
numerical_cols <- c("Age", "Years.at.Company", "Monthly.Income",
                    "Number.of.Promotions", "Distance.from.Home",
                    "Number.of.Dependents", "Company.Tenure")

ord_cate_col <- c("Work.Life.Balance", "Job.Satisfaction", "Performance.Rating",
                  "Education.Level", "Job.Level", "Company.Size",
                  "Company.Reputation", "Employee.Recognition")

nomi_cate_col <- c("Gender", "Job.Role", "Overtime", "Marital.Status", 
                   "Remote.Work", "Leadership.Opportunities",
                   "Innovation.Opportunities", "Attrition")

all_cates <- c(ord_cate_col, nomi_cate_col)

emp_clean[all_cates] <- lapply(emp_clean[all_cates], clean_text)


#------------------------------------------------------------------------------------------------------
# Data pre-processing section
#------------------------------------------------------------------------------------------------------

# Convert categorical cols into factor

# Define levels for ordinal cols
order_levels <- list(
  Work.Life.Balance = c("poor","fair","good","excellent"),
  Job.Satisfaction = c("low","medium","high","very high"),
  Performance.Rating = c("low","below average","average","high"),
  Education.Level = c("high school","bachelor’s degree","associate degree","master’s degree","phd"),
  Job.Level = c("entry","mid","senior"),
  Company.Size = c("small","medium","large"),
  Company.Reputation = c("poor","fair","good","excellent"),
  Employee.Recognition = c("low","medium","high","very high")
)

for (col in ord_cate_col){
  emp_clean[[col]] <- factor(emp_clean[[col]],
                             levels = order_levels[[col]],
                             ordered = TRUE)
}

emp_clean[nomi_cate_col] <- lapply(emp_clean[nomi_cate_col], factor)

#-------------------------------------------------------------------------------

# MICE Imputation

#Predictor Matrix
pred <- make.predictorMatrix(emp_clean)

pred[, "Employee.ID"] <- 0
pred["Employee.ID", ] <- 0

methods <- make.method(emp_clean)

# Remove ID col from being predicted
methods["Employee.ID"] <- ""

# Set best method for each col data type
methods[numerical_cols] <- "pmm"
methods[nomi_cate_col] <- "polyreg"
methods[ord_cate_col]  <- "polr"

imputation <- mice(
  emp_clean,
  m = 10,                 
  maxit = 10,             
  method = methods,
  predictorMatrix = pred,
  seed = 123
)

completed_ds <- complete(imputation, 1)

#-------------------------------------------------------------------------------

# One-Hot Encoding

dum <- dummyVars(~., data = completed_ds[all_cates])
cate_encode <- as.data.frame(predict(dum, newdata = completed_ds[all_cates]))

#-------------------------------------------------------------------------------

# Combine numerical and categorical cols

empNew <- cbind(completed_ds[numerical_cols], cate_encode)
