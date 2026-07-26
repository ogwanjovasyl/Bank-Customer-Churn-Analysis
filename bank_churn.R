install.packages("readr")
install.packages("dplyr")
library(readr)
library(dplyr)

url <- "https://raw.githubusercontent.com/sharmaroshan/Churn-Modelling-Dataset/master/Churn_Modelling.csv"

bank_churn <- read_csv(url)

View(bank_churn)

colSums(is.na(bank_churn))

bank_churn <- bank_churn %>% select(-RowNumber, -CustomerId, -Surname)
View(bank_churn)

bank_churn <- bank_churn %>% mutate(BalanceSalaryRatio = Balance / EstimatedSalary)

bank_churn <- bank_churn %>% mutate(AgeGroup = case_when(
  Age >= 18 & Age <= 30 ~ "young",
  Age >= 31 & Age <= 40 ~ "adult",
  Age >= 41 & Age <= 50 ~ "senior",
  Age > 50 & Age <= 60 ~ "elder"
))
View(bank_churn)

View(bank_churn)


bank_churn <- bank_churn %>% mutate(cr_ratings = case_when(
    CreditScore > 300 & CreditScore <= 579 ~ "poor",
    CreditScore >= 580 & CreditScore <= 669 ~ "fair",
    CreditScore >= 670 & CreditScore <= 739 ~ "good",
    CreditScore >= 740 & CreditScore <= 799 ~ "very good",
    CreditScore >= 800 & CreditScore <= 850 ~ "excellent"
))

View(bank_churn)

bank_churn <- bank_churn %>% mutate(
    wealth = EstimatedSalary + Balance
)

glimpse(bank_churn)

bank_churn <- bank_churn %>% mutate(
    Exited = as.character(Exited),
    HasCrCard = as.character(HasCrCard),
    IsActiveMember = as.character(IsActiveMember)
)

bank_churn <- bank_churn %>% mutate(Exited = case_when(
    Exited == 1 ~ "Exited",
    Exited == 0 ~ "Didn't Exit"
))


# overall churn ratio
churn_ratio <- mean(bank_churn$Exited == "Exited")
churn_ratio

install.packages("ggplot2")
library(ggplot2)

# churn rate by geography
churn_by_geography <- bank_churn %>%
    group_by(Geography) %>%
    summarise(ChurnPercentage = mean(Exited == "1") * 100)

ggplot(churn_by_geography, aes(x = Geography, y = ChurnPercentage)) +
    geom_col(fill = "steelblue") +
    labs(title = "Churn Percentage by Geography", x = "Geography", y = "Churn Percentage (%)")

# helper: shapiro test on a sample (shapiro.test errors above n = 5000)
check_normality <- function(x) shapiro.test(sample(x, min(5000, length(x))))

# anova: churn rate by geography
anova_geography <- aov(ifelse(Exited == "Exited", 1, 0) ~ Geography, data = bank_churn)
summary(anova_geography)

# ANOVA assumes a continuous, ~normal response, but Exited is binary (0/1) so this is violated
check_normality(residuals(anova_geography))

# correct alternative: chi-square test of independence (both variables are categorical)
chisq.test(table(bank_churn$Geography, bank_churn$Exited))




# churn rate by gender
churn_by_gender <- bank_churn %>%
    group_by(Gender) %>%
    summarise(ChurnPercentage = mean(Exited == "1") * 100)

ggplot(churn_by_gender, aes(x = Gender, y = ChurnPercentage)) +
    geom_col(fill = "steelblue") +
    labs(title = "Churn Percentage by Gender", x = "Gender", y = "Churn Percentage (%)")
# t test: churn rate by gender
t.test(ifelse(Exited == "Exited", 1, 0) ~ Gender, data = bank_churn)

# t-test assumes a continuous, ~normal response, but Exited is binary (0/1) so this is violated
check_normality(ifelse(bank_churn$Exited == "Exited", 1, 0))

# correct alternative: two-sample test of proportions
prop.test(table(bank_churn$Gender, bank_churn$Exited))


# age distribution by churn
ggplot(bank_churn, aes(x = Exited, y = Age)) +
    geom_boxplot(fill = "steelblue") +
    labs(title = "Age Distribution by Churn", x = "Exited", y = "Age")

# agegroup count by exited
ggplot(bank_churn, aes(x = AgeGroup, fill = Exited)) +
    geom_bar(position = "dodge") +
    labs(title = "Count of Exited by Age Group", x = "Age Group", y = "Count")
# chi-square test: agegroup and exited
chisq_agegroup <- chisq.test(table(bank_churn$AgeGroup, bank_churn$Exited)) # there is strong evidence to sugest that agegroup affects exitiing
chisq_agegroup

# chi-square assumes expected cell counts >= 5 - check this assumption
chisq_agegroup$expected

# correct alternative when expected counts are too low
if (any(chisq_agegroup$expected < 5)) {
    fisher.test(table(bank_churn$AgeGroup, bank_churn$Exited), simulate.p.value = TRUE)
}


# balance distribution by exited
ggplot(bank_churn, aes(x = Exited, y = Balance)) +
    geom_boxplot(fill = "steelblue") +
    labs(title = "Balance Distribution by Churn", x = "Exited", y = "Balance")
# t test: balance distribution by exited
t.test(Balance ~ Exited, data = bank_churn)

# t-test assumes each group is ~normally distributed - check this assumption
check_normality(bank_churn$Balance[bank_churn$Exited == "Exited"])
check_normality(bank_churn$Balance[bank_churn$Exited == "Didn't Exit"])

# balance is not normally distributed in either group (p < 0.05) - assumption violated
# correct alternative: Wilcoxon rank-sum test (non-parametric)
wilcox.test(Balance ~ Exited, data = bank_churn)

# salary distribution by exited
ggplot(bank_churn, aes(x = Exited, y = EstimatedSalary)) +
    geom_boxplot(fill = "steelblue") +
    labs(title = "Balance Distribution by Churn", x = "Exited", y = "Balance")
t.test(EstimatedSalary ~ Exited, data = bank_churn)

# t-test assumes each group is ~normally distributed - check this assumption
check_normality(bank_churn$EstimatedSalary[bank_churn$Exited == "Exited"])
check_normality(bank_churn$EstimatedSalary[bank_churn$Exited == "Didn't Exit"])

# estimated salary is not normally distributed in either group (p < 0.05) - assumption violated
# correct alternative: Wilcoxon rank-sum test (non-parametric)
wilcox.test(EstimatedSalary ~ Exited, data = bank_churn)

# wealth distribution by exited
ggplot(bank_churn, aes(x = Exited, y = wealth)) +
    geom_boxplot(fill = "steelblue") +
    labs(title = "Balance Distribution by Churn", x = "Exited", y = "Balance")
t.test(wealth ~ Exited, data = bank_churn)

# t-test assumes each group is ~normally distributed - check this assumption
check_normality(bank_churn$wealth[bank_churn$Exited == "Exited"])
check_normality(bank_churn$wealth[bank_churn$Exited == "Didn't Exit"])

# wealth is not normally distributed in either group (p < 0.05) - assumption violated
# correct alternative: Wilcoxon rank-sum test (non-parametric)
wilcox.test(wealth ~ Exited, data = bank_churn)


# credit score distribution by exited
ggplot(bank_churn, aes(x = Exited, y = CreditScore)) +
    geom_boxplot(fill = "steelblue") +
    labs(title = "Credit Score Distribution by Churn", x = "Exited", y = "Credit Score")
# t test: credit score by exited
t.test(CreditScore ~ Exited, data = bank_churn)

# t-test assumes each group is ~normally distributed - check this assumption
check_normality(bank_churn$CreditScore[bank_churn$Exited == "Exited"])
check_normality(bank_churn$CreditScore[bank_churn$Exited == "Didn't Exit"])

# correct alternative: Wilcoxon rank-sum test (non-parametric)
wilcox.test(CreditScore ~ Exited, data = bank_churn)


# percentage of each credit rating in the whole population
cr_ratings_pct <- bank_churn %>%
    count(cr_ratings) %>%
    mutate(Percentage = n / sum(n) * 100)
cr_ratings_pct
ggplot(cr_ratings_pct, aes(x = cr_ratings, y = Percentage, fill = cr_ratings)) +
    geom_col() +
    labs(title = "Percentage of Credit Ratings in Population", x = "Credit Rating", y = "Percentage (%)")
# most peple in the bank have fair credit score 

# churn count by credit rating
ggplot(bank_churn, aes(x = cr_ratings, fill = Exited)) +
    geom_bar(position = "dodge") +
    labs(title = "Count of Exited by Credit Rating", x = "Credit Rating", y = "Count")

# chi-square test: credit rating and exited
chisq_crratings <- chisq.test(table(bank_churn$cr_ratings, bank_churn$Exited))
chisq_crratings # exiting does not depend on credit reating

# chi-square assumes expected cell counts >= 5 - check this assumption
chisq_crratings$expected

# correct alternative when expected counts are too low
if (any(chisq_crratings$expected < 5)) {
    fisher.test(table(bank_churn$cr_ratings, bank_churn$Exited), simulate.p.value = TRUE)
}


# tenure distribution by exited
ggplot(bank_churn, aes(x = Exited, y = Tenure)) +
    geom_boxplot(fill = "steelblue") +
    labs(title = "Tenure Distribution by Churn", x = "Exited", y = "Tenure")
# t test: tenure by exited
t.test(Tenure ~ Exited, data = bank_churn)

# t-test assumes each group is ~normally distributed - check this assumption
check_normality(bank_churn$Tenure[bank_churn$Exited == "Exited"])
check_normality(bank_churn$Tenure[bank_churn$Exited == "Didn't Exit"])

# correct alternative: Wilcoxon rank-sum test (non-parametric)
wilcox.test(Tenure ~ Exited, data = bank_churn)


# churn count by number of products
ggplot(bank_churn, aes(x = factor(NumOfProducts), fill = Exited)) +
    geom_bar(position = "dodge") +
    labs(title = "Count of Exited by Number of Products", x = "Number of Products", y = "Count")

# chi-square test: number of products and exited
chisq_numproducts <- chisq.test(table(bank_churn$NumOfProducts, bank_churn$Exited))
chisq_numproducts

# chi-square assumes expected cell counts >= 5 - check this assumption
chisq_numproducts$expected

# correct alternative when expected counts are too low
if (any(chisq_numproducts$expected < 5)) {
    fisher.test(table(bank_churn$NumOfProducts, bank_churn$Exited), simulate.p.value = TRUE)
}

# check if all members with 4 products exited
all(bank_churn$Exited[bank_churn$NumOfProducts == 4] == "Exited")
# all members who had 4 products exited 

# churn count by has credit card
ggplot(bank_churn, aes(x = HasCrCard, fill = Exited)) +
    geom_bar(position = "dodge") +
    labs(title = "Count of Exited by Has Credit Card", x = "Has Credit Card", y = "Count")

# chi-square test: has credit card and exited
chisq_hascrcard <- chisq.test(table(bank_churn$HasCrCard, bank_churn$Exited))
chisq_hascrcard

# chi-square assumes expected cell counts >= 5 - check this assumption
chisq_hascrcard$expected

# correct alternative when expected counts are too low
if (any(chisq_hascrcard$expected < 5)) {
    fisher.test(table(bank_churn$HasCrCard, bank_churn$Exited))
}


# churn count by active membership
ggplot(bank_churn, aes(x = IsActiveMember, fill = Exited)) +
    geom_bar(position = "dodge") +
    labs(title = "Count of Exited by Active Membership", x = "Is Active Member", y = "Count")

# chi-square test: active membership and exited
chisq_activemember <- chisq.test(table(bank_churn$IsActiveMember, bank_churn$Exited))
chisq_activemember

# chi-square assumes expected cell counts >= 5 - check this assumption
chisq_activemember$expected

# correct alternative when expected counts are too low
if (any(chisq_activemember$expected < 5)) {
    fisher.test(table(bank_churn$IsActiveMember, bank_churn$Exited))
}

#*****************************************************

install.packages("caret")
library(caret)

install.packages("car")
library(car)

# stratified train/test split - preserves the churn rate in both train and test sets
set.seed(123)
train_index <- createDataPartition(bank_churn$Exited, p = 0.7, list = FALSE)
train_data <- bank_churn[train_index, ]
test_data <- bank_churn[-train_index, ]

# logistic regression: predict Exited using all other predictors
# wealth, AgeGroup, and cr_ratings are excluded - they're redundant, derived versions
# of variables already in the model (wealth = Balance + EstimatedSalary exactly;
# AgeGroup and cr_ratings are just binned versions of Age and CreditScore)
# NumOfProducts is refit as a factor - churn jumps sharply at 3-4 products, a pattern
# a single continuous/linear term can't capture
logit_model <- glm(as.factor(Exited) ~ . - wealth - AgeGroup - cr_ratings - NumOfProducts + as.factor(NumOfProducts), data = train_data, family = "binomial")
summary(logit_model)

# check for multicollinearity among the remaining predictors
vif(logit_model)

# predicted probabilities and classes on the held-out test set
predicted_prob <- predict(logit_model, newdata = test_data, type = "response")
predicted_class <- ifelse(predicted_prob > 0.2, "Exited", "Didn't Exit")

# accuracy on unseen data
mean(predicted_class == test_data$Exited)

print(confusionMatrix(as.factor(predicted_class), as.factor(test_data$Exited), positive = "Exited"))


