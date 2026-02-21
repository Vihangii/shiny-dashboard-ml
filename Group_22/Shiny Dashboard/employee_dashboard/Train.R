library(rpart)

data <- read.csv("Cleaned_Employee_Data_Enc.csv")

dt_model <- rpart(Attrition.left ~ ., data = data) 

colnames(data)

saveRDS(dt_model, "models/Decision_Tree_model.rds")

dt_model <- readRDS("models/Decision_Tree_model.rds")
class(dt_model)

class(log_model)

data$Attrition.left <- as.factor(data$Attrition.left)

log_model <- glm(Attrition.left ~ ., data = data, family = binomial)
saveRDS(log_model, "models/Regression Model.rds")

# Verify
log_model <- readRDS("models/Regression Model.rds")
class(log_model)  # Expected: "glm"

library(e1071)

nb_model <- naiveBayes(Attrition.left ~ ., data = data)
saveRDS(nb_model, "models/naive_bayes_model.rds")

# Verify
nb_model <- readRDS("models/naive_bayes_model.rds")
class(nb_model)   # Expected: "naiveBayes"

set.seed(123)  # for reproducibility
km_model <- kmeans(data[, c("Years.at.Company", "Monthly.Income")], centers = 3)  
# replace Feature1, Feature2 with numeric columns

saveRDS(km_model, "models/k-mean model.rds")

# Verify
km_model <- readRDS("models/k-mean model.rds")
class(km_model)  # Expected: "kmeans"
