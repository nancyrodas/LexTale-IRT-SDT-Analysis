setwd('') #set to personal path
dataset1 <- read.csv("ETLangData_FromRC.csv")
dataset2 <- read.csv("LQLangData_FromRC.csv")

# Find common columns
common_cols <- intersect(names(dataset1), names(dataset2))

# Bind only common columns
combined <- rbind(dataset1[, common_cols], dataset2[, common_cols])

#Parental education descriptives

#Language descriptives
summary(combined$Question.3.English)
describe(combined$Question.3.English)
summary(combined$Question.3.Spanish)
describe(combined$Question.3.Spanish)

#From the BLP
summary(combined$blp_z)
describe(combined$blp_z)