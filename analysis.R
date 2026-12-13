##############################################################################
## 7COM1079 Team Research and Development Project - analysis.R
## Data: Credit Card Approval Prediction (Cleaned Version), Application_Data.csv
##
## RQ: Is there a difference in annual income between male and female
##     credit card applicants?
##   H0: male and female annual incomes come from the same distribution
##       (neither group tends to have the higher income)
##   H1: one group tends to have the higher income (two-sided)
##   Test: Wilcoxon rank-sum test (income is not normal), alpha = 0.05
##
## Usage (from this folder):  Rscript analysis.R > Rscript.log 2>&1
## Packages: dplyr and ggplot2 (coord_transform from 4.0.0, coord_trans before)
##############################################################################
install.packages(c("dplyr", "ggplot2"))
library(dplyr, warn.conflicts = FALSE)
library(ggplot2)
options(width = 110)

#### Step 1: read the file ####################################################
# Text columns are padded with trailing spaces, so strip.white = TRUE trims them
raw <- read.csv("Application_Data.csv", strip.white = TRUE, stringsAsFactors = FALSE)
cat("Rows x columns:", dim(raw), "\n")
cat("Missing values in the whole file:", sum(is.na(raw)), "\n")
cat("Distinct Applicant_ID values:", n_distinct(raw$Applicant_ID), "\n")
cat("Applicant gender codes:\n")
print(table(raw$Applicant_Gender))

# Status is not a separate approval decision: it is 0 whenever an account has
# at least as many bad-debt months as good-debt months
cat("\nStatus against (Total_Bad_Debt >= Total_Good_Debt):\n")
print(table(Status = raw$Status, bad_at_least_good = raw$Total_Bad_Debt >= raw$Total_Good_Debt))

#### Step 2: keep one row per applicant ########################################
# Each row is a card account. Many applicants hold several accounts, so the
# same personal details repeat under different IDs (up to 51 times). Income
# and gender belong to the person, so repeated profiles are kept only once.
profile_cols <- c("Applicant_Gender", "Owned_Car", "Owned_Realty", "Total_Children",
                  "Total_Income", "Income_Type", "Education_Type", "Family_Status",
                  "Housing_Type", "Owned_Work_Phone", "Owned_Phone", "Owned_Email",
                  "Job_Title", "Total_Family_Members", "Applicant_Age", "Years_of_Working")

cat("\nRows per applicant profile (number of profiles with 1, 2, ... rows):\n")
print(table(table(do.call(paste, raw[profile_cols]))))

applicants <- raw %>%
  distinct(across(all_of(profile_cols)), .keep_all = TRUE) %>%
  mutate(Gender = factor(Applicant_Gender, levels = c("F", "M"),
                         labels = c("Female", "Male"))) %>%
  select(Applicant_ID, Gender, Total_Income)

cat("\nApplicants kept:", nrow(applicants), "of", nrow(raw), "rows\n")
print(table(applicants$Gender))


#### Step 3: descriptive statistics ############################################
income_summary <- applicants %>%
  group_by(Gender) %>%
  summarise(n = n(),
            mean = round(mean(Total_Income)),
            sd = round(sd(Total_Income)),
            median = median(Total_Income),
            q1 = quantile(Total_Income, 0.25),
            q3 = quantile(Total_Income, 0.75),
            min = min(Total_Income),
            max = max(Total_Income),
            skewness = round(mean((Total_Income - mean(Total_Income))^3) /
                               sd(Total_Income)^3, 2))
cat("\nAnnual income by gender:\n")
print(as.data.frame(income_summary))
cat("Share of incomes that are multiples of 4,500:",
    round(mean(applicants$Total_Income %% 4500 == 0), 3), "\n")




#### Step 4: normality check ###################################################
female <- applicants$Total_Income[applicants$Gender == "Female"]
male <- applicants$Total_Income[applicants$Gender == "Male"]

# shapiro.test accepts up to 5,000 values; both groups are below that
cat("\nShapiro-Wilk test, female applicants:\n")
print(shapiro.test(female))
cat("Shapiro-Wilk test, male applicants:\n")
print(shapiro.test(male))
# Both p-values are far below 0.05 and both groups are right-skewed (Figure 2),
# so the Wilcoxon rank-sum test is used instead of a t-test     im doing this project for the my team research project everyone is doing two tasks my task is the above two things help me to do the both tasks and i want to push this to git help me to write the messages to commit 

#### Step 5: hypothesis test ###################################################
income_test <- wilcox.test(Total_Income ~ Gender, data = applicants, conf.int = TRUE)
print(income_test)

z_value <- qnorm(income_test$p.value / 2)
effect_r <- abs(z_value) / sqrt(nrow(applicants))
cat("Difference in medians (female - male):", median(female) - median(male), "\n")
cat("Z:", round(z_value, 2), "\n")
cat("Effect size r = |Z| / sqrt(N):", round(effect_r, 2), "\n")
cat("Chance that a random female applicant earns more than a random male applicant",
    "(ties count half):", round(unname(income_test$statistic) / (length(female) * length(male)), 3), "\n")
cat("Decision at alpha = 0.05:",
    ifelse(income_test$p.value < 0.05, "reject H0", "do not reject H0"), "\n")

#### Step 6: sensitivity check on all account rows #############################
# Same test without removing repeated profiles (applicants with several cards
# are then counted several times)
all_rows_test <- wilcox.test(Total_Income ~ Applicant_Gender, data = raw, conf.int = TRUE)
cat("\nSensitivity check, all", nrow(raw), "rows:\n")
print(all_rows_test)
cat("Effect size r (all rows):",
    round(abs(qnorm(all_rows_test$p.value / 2)) / sqrt(nrow(raw)), 2), "\n")