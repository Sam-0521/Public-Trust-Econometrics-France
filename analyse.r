################################################################################
################################################################################
############################## ECONOMETRICS PROJECT ###########################
################################################################################
################################################################################

# Set your working directory to the folder containing the data file
setwd(".")

library(questionr)
library(readxl)
library(tidyverse)
library(ggplot2) # for the chart with confidence intervals

# NOTE: The dataset "cdv_fusion_1979_2022_credoc.csv" is not included in this
# repository due to data sharing restrictions. Please contact the data provider
# (CREDOC) to obtain access to the original data.
read.csv2("cdv_fusion_1979_2022_credoc.csv", sep = ",", header = TRUE) -> datamed

################################################################################
################################ DATA PREPARATION ##############################
################################################################################

############################### VARIABLE SELECTION #############################
names(datamed)
new_data <- datamed[, c("CONFGOUV", "SEXE", "AGE", "ANNEFUZ2", "DIPLOME", "SITUEMP3", "REVTOT7")]

############# REMOVING MISSING VALUES FROM GOVERNMENT TRUST (CONFGOUV) #########
freq.na(new_data$CONFGOUV)
# ~36% missing values
# We keep only observations from 2001 onwards, the year the question started being asked
new_data <- new_data[new_data$ANNEFUZ2 > 22, ]
freq.na(new_data$CONFGOUV)
# 0% missing values

#################### RECODING THE SURVEY YEAR VARIABLE ########################
new_data$ANNEE <- fct_collapse(as.factor(new_data$ANNEFUZ2),
                               "2001" = "23",
                               "2002" = "24",
                               "2003" = "25",
                               "2004" = "26",
                               "2005" = "27",
                               "2006" = "28",
                               "2007" = "29",
                               "2008" = "30",
                               "2009" = "31",
                               "2010" = "32",
                               "2011" = "33",
                               "2012" = "34",
                               "2013" = "35",
                               "2014" = "36",
                               "2015" = c("37", "38"),
                               "2016" = "39",
                               "2017" = "40",
                               "2018" = "41",
                               "2019" = "42",
                               "2020" = c("43", "44", "45"),
                               "2021" = c("46", "47", "48"),
                               "2022" = c("49", "50", "51"))

###################### RECODING THE CONFGOUV VARIABLE #########################
#### REMOVING "DON'T KNOW" RESPONSES ####
table(new_data$CONFGOUV)
freq(new_data$CONFGOUV)
# Category 5 ("don't know") contains 1869 values, i.e. ~2.6% of all values
# Negligible, so we can safely remove them
new_data <- new_data[new_data$CONFGOUV != 5, ]
freq(new_data$CONFGOUV)
# CONFGOUV can now be treated approximately as a quantitative variable

#### CREATING 2 BINARY VERSIONS OF CONFGOUV ####
new_data$CONFGOUV_OUI_NON <- fct_collapse(as.factor(new_data$CONFGOUV),
                                          "1" = c("1", "2"),
                                          "0" = c("3", "4"))
new_data$CONFGOUV_DEFIANT <- fct_collapse(as.factor(new_data$CONFGOUV),
                                          "1" = c("1", "2", "3"),
                                          "0" = c("4"))

################################################################################
########################## BIVARIATE ANALYSIS ##################################
################################################################################

#################### ANALYSIS OF CONFGOUV OVER TIME ###########################

#### Overall mean ####
overall_mean <- mean(new_data$CONFGOUV, na.rm = TRUE)
overall_mean
# Close to 1 = high trust
# Close to 4 = no trust at all
# Overall mean: ~2.97
# The average response corresponds to "rather not confident"

#### Statistical test (ANOVA) ####
aov(new_data$CONFGOUV ~ new_data$ANNEE) -> aov
summary(aov)
# p-value < 2e-16
# We reject the null hypothesis
# Year is a statistically highly significant predictor of government trust
# Trust in government does evolve significantly over time

#### Chi-squared test ####
tab <- table(new_data$CONFGOUV, new_data$ANNEE)
chisq.test(tab)
tab_OUI_NON <- table(new_data$CONFGOUV_OUI_NON, new_data$ANNEE)
chisq.test(tab_OUI_NON)
tab_DEFIANT <- table(new_data$CONFGOUV_DEFIANT, new_data$ANNEE)
chisq.test(tab_DEFIANT)
# For all three: p-value < 2e-16
# We reject the null hypothesis
# There is a statistically highly significant relationship
# between year and trust (whether binary or extreme)

#### Mean trust over time ####
annee <- seq(2001, 2022, 1)
moyenne <- tapply(new_data$CONFGOUV, new_data$ANNEE, mean, na.rm = TRUE)
plot(annee, moyenne,
     type = "l",
     xlab = "Year",
     ylab = "Mean trust",
     main = "Evolution of trust in government\nover time")
# The plot shows significant fluctuations across years

#### Plot with confidence intervals for CONFGOUV ####
# Calculate count, mean and standard deviation by year
confgouv_stats <- new_data %>% group_by(ANNEE) %>%
  summarise(count = n(),
            mean_val = mean(CONFGOUV, na.rm = TRUE),
            std_dev = sd(CONFGOUV, na.rm = TRUE))
# Add standard error column
confgouv_stats <- confgouv_stats %>%
  mutate(std_error = std_dev / sqrt(count))
# Compute 95% confidence intervals
confgouv_stats <- confgouv_stats %>%
  mutate(ci_lower = mean_val - (1.96 * std_error),
         ci_upper = mean_val + (1.96 * std_error))
# Convert year (factor) to numeric for a continuous X axis
confgouv_stats <- confgouv_stats %>%
  mutate(ANNEE_num = as.numeric(as.character(ANNEE)))

# Plot with confidence interval
ggplot(confgouv_stats, aes(x = ANNEE_num, y = mean_val)) +
  # Confidence interval ribbon (transparent blue)
  geom_ribbon(aes(ymin = ci_lower, ymax = ci_upper), fill = "royalblue", alpha = 0.2) +
  # Trend line
  geom_line(color = "royalblue", size = 1) +
  # Points for each year
  geom_point(color = "royalblue") +
  # Axis and title customisation
  scale_x_continuous(breaks = seq(2001, 2022, 1)) +
  labs(
    title = "Evolution of trust in government (2001-2022)",
    subtitle = "Annual mean and 95% confidence interval",
    x = "Year",
    y = "Mean trust",
    caption = "Source: CREDOC | Note: 1 = Very confident, 4 = Not confident at all"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        panel.grid.minor = element_blank())

#### Plot with CI for CONFGOUV_OUI_NON ####
# Calculate proportion and count
prop_trust <- new_data %>% group_by(ANNEE) %>%
  summarise(count = n(),
            prop = sum(CONFGOUV_OUI_NON == "1") / n())
# Compute 95% CI for proportions
prop_trust <- prop_trust %>%
  mutate(ci_lower = prop - 1.96 * (sqrt((prop * (1 - prop)) / count)),
         ci_upper = prop + 1.96 * (sqrt((prop * (1 - prop)) / count)),
         ANNEE_num = as.numeric(as.character(ANNEE)))
# Plot
ggplot(prop_trust, aes(x = ANNEE_num, y = prop)) +
  geom_ribbon(aes(ymin = ci_lower, ymax = ci_upper), fill = "darkgreen", alpha = 0.2) +
  geom_line(color = "darkgreen", size = 1) +
  geom_point(color = "darkgreen") +
  scale_x_continuous(breaks = seq(2001, 2022, 1)) +
  scale_y_continuous(labels = scales::percent) +
  labs(title = "Evolution of the share of trusting respondents (Cat. 1 & 2)",
       x = "Year", y = "Share of trust") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

#### Plot with CI for CONFGOUV_DEFIANT ####
# Calculate proportion and count
prop_distrust <- new_data %>% group_by(ANNEE) %>%
  summarise(count = n(),
            prop = sum(CONFGOUV_DEFIANT == "0") / n())
# Compute 95% CI for proportions
prop_distrust <- prop_distrust %>%
  mutate(ci_lower = prop - 1.96 * (sqrt((prop * (1 - prop)) / count)),
         ci_upper = prop + 1.96 * (sqrt((prop * (1 - prop)) / count)),
         ANNEE_num = as.numeric(as.character(ANNEE)))
# Plot
ggplot(prop_distrust, aes(x = ANNEE_num, y = prop)) +
  geom_ribbon(aes(ymin = ci_lower, ymax = ci_upper), fill = "hotpink", alpha = 0.2) +
  geom_line(color = "hotpink", size = 1) +
  geom_point(color = "hotpink") +
  scale_x_continuous(breaks = seq(2001, 2022, 1)) +
  scale_y_continuous(labels = scales::percent) +
  labs(title = "Evolution of the share of strongly distrustful respondents",
       x = "Year", y = "Share of distrust") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

########################## CONFGOUV AND GENDER #################################
new_data$SEXE <- fct_collapse(as.factor(new_data$SEXE),
                              "Male" = "1",
                              "Female" = "2")
# Mean by gender
tapply(new_data$CONFGOUV, new_data$SEXE, mean, na.rm = TRUE)
t.test(new_data$CONFGOUV ~ new_data$SEXE)
# Male: 2.92  Female: 2.99
# Slight gap between the two genders
# Women have slightly less trust in government than men
# Is this difference statistically significant?
aov(new_data$CONFGOUV ~ new_data$SEXE) -> aov
summary(aov)
# p-value < 2e-16: very strong statistical significance
# Gender has a statistically highly significant effect
# on trust in government

################################## AGE VARIABLE ################################
#### RECODING AGE INTO AGE GROUPS ####
new_data$TRANCHE_AGE <- cut(new_data$AGE,
                            breaks = c(17, 24, 34, 49, 64, Inf),
                            labels = c("15-24", "25-34",
                                       "35-49", "50-64", "65+"))
#### DESCRIPTIVE STATISTICS ####
table(new_data$TRANCHE_AGE)
freq(new_data$TRANCHE_AGE)

#### MEAN CONFGOUV BY AGE GROUP ####
tapply(new_data$CONFGOUV, new_data$TRANCHE_AGE, mean, na.rm = TRUE)
# Close to 1 = high trust
# Close to 4 = no trust at all

#### ANOVA: DOES AGE AFFECT CONFGOUV? ####
aov(new_data$CONFGOUV ~ new_data$TRANCHE_AGE) -> aov_age
summary(aov_age)
# If p-value < 0.05: age has a statistically significant effect
# on trust in government

#### CHI-SQUARED TEST: AGE GROUP AND CONFGOUV (BINARY) ####
tab_age_oui_non <- table(new_data$CONFGOUV_OUI_NON, new_data$TRANCHE_AGE)
chisq.test(tab_age_oui_non)
tab_age_deviant <- table(new_data$CONFGOUV_DEFIANT, new_data$TRANCHE_AGE)
chisq.test(tab_age_deviant)

#### PLOT: MEAN CONFGOUV BY AGE GROUP WITH CI ####
age_stats <- new_data %>%
  group_by(TRANCHE_AGE) %>%
  summarise(count = n(),
            mean_val = mean(CONFGOUV, na.rm = TRUE),
            std_dev = sd(CONFGOUV, na.rm = TRUE)) %>%
  mutate(std_error = std_dev / sqrt(count),
         ci_lower = mean_val - 1.96 * std_error,
         ci_upper = mean_val + 1.96 * std_error,
         AGE_num = as.numeric(TRANCHE_AGE))
age_labels <- levels(new_data$TRANCHE_AGE)

ggplot(age_stats, aes(x = AGE_num, y = mean_val)) +
  geom_ribbon(aes(ymin = ci_lower, ymax = ci_upper), fill = "steelblue", alpha = 0.2) +
  geom_line(color = "steelblue", size = 1) +
  geom_point(color = "steelblue") +
  scale_x_continuous(breaks = 1:5, labels = age_labels) +
  labs(title = "Mean trust in government by age group",
       subtitle = "Mean and 95% confidence interval",
       x = "Age group",
       y = "Mean trust",
       caption = "Source: CREDOC | Note: 1 = Very confident, 4 = Not confident at all") +
  theme_minimal() +
  theme(panel.grid.minor = element_blank())

#### PLOT: SHARE OF TRUSTING RESPONDENTS BY AGE GROUP WITH CI ####
age_prop_stats <- new_data %>%
  group_by(TRANCHE_AGE) %>%
  summarise(count = n(),
            prop = sum(CONFGOUV_OUI_NON == "1") / n()) %>%
  mutate(ci_lower = prop - 1.96 * sqrt((prop * (1 - prop)) / count),
         ci_upper = prop + 1.96 * sqrt((prop * (1 - prop)) / count),
         AGE_num = as.numeric(TRANCHE_AGE))

ggplot(age_prop_stats, aes(x = AGE_num, y = prop)) +
  geom_ribbon(aes(ymin = ci_lower, ymax = ci_upper), fill = "darkgreen", alpha = 0.2) +
  geom_line(color = "darkgreen", size = 1) +
  geom_point(color = "darkgreen") +
  scale_x_continuous(breaks = 1:5, labels = age_labels) +
  scale_y_continuous(labels = scales::percent) +
  labs(title = "Share of trusting respondents by age group",
       subtitle = "Proportion and 95% confidence interval",
       x = "Age group",
       y = "Share of trust") +
  theme_minimal() +
  theme(panel.grid.minor = element_blank())

tapply(new_data$CONFGOUV, new_data$TRANCHE_AGE, mean, na.rm = TRUE)
aov(new_data$CONFGOUV ~ new_data$TRANCHE_AGE) |> summary()
# The 35-64 age group shows the lowest trust (scores ~3.02 to 3.04), while the
# 15-24 and 65+ groups are relatively more trusting (~2.87). The relationship is
# therefore non-linear and follows an inverted-U shape: distrust peaks at
# middle adulthood. The ANOVA confirms these differences are highly significant
# (p < 2e-16).

############################### INCOME VARIABLE ################################
#### RECODING THE REVTOT7 VARIABLE ####
# REVTOT7 is coded from 1 (lowest income) to 7 (highest income)
new_data$REVTOT7 <- fct_collapse(as.factor(new_data$REVTOT7),
                                 "Under 900" = "1",
                                 "900 - 1500" = "2",
                                 "1500 - 2300" = "3",
                                 "2300 - 3100" = "4",
                                 "3100 - 4000" = "5",
                                 "4000 and above" = "6",
                                 "Not declared (don't know / refused)" = "7")
# Numeric column created AFTER recoding (rank 1-7 of the factor)
new_data$REVTOT7_num <- as.numeric(new_data$REVTOT7)
rev_labels <- levels(new_data$REVTOT7)

#### REMOVING MISSING VALUES FROM REVTOT7 ####
freq.na(new_data$REVTOT7)
new_data_rev <- new_data[!is.na(new_data$REVTOT7_num), ]
freq.na(new_data_rev$REVTOT7)

#### DESCRIPTIVE STATISTICS ####
table(new_data_rev$REVTOT7)
freq(new_data_rev$REVTOT7)

#### MEAN CONFGOUV BY INCOME CATEGORY ####
tapply(new_data_rev$CONFGOUV, new_data_rev$REVTOT7, mean, na.rm = TRUE)
# Close to 1 = high trust
# Close to 4 = no trust at all

#### ANOVA: DOES INCOME AFFECT CONFGOUV? ####
aov(new_data_rev$CONFGOUV ~ new_data_rev$REVTOT7) -> aov_rev
summary(aov_rev)
# If p-value < 0.05: income has a statistically significant effect
# on trust in government

#### CHI-SQUARED TEST: REVTOT7 AND CONFGOUV (BINARY) ####
tab_rev_oui_non <- table(new_data_rev$CONFGOUV_OUI_NON, new_data_rev$REVTOT7)
chisq.test(tab_rev_oui_non)
tab_rev_deviant <- table(new_data_rev$CONFGOUV_DEVIANT, new_data_rev$REVTOT7)
chisq.test(tab_rev_deviant)

#### PLOT: MEAN CONFGOUV BY INCOME CATEGORY WITH CI ####
income_stats <- new_data_rev %>%
  group_by(REVTOT7_num, REVTOT7) %>%
  summarise(count = n(),
            mean_val = mean(CONFGOUV, na.rm = TRUE),
            std_dev = sd(CONFGOUV, na.rm = TRUE),
            .groups = "drop") %>%
  mutate(std_error = std_dev / sqrt(count),
         ci_lower = mean_val - 1.96 * std_error,
         ci_upper = mean_val + 1.96 * std_error)

ggplot(income_stats, aes(x = REVTOT7_num, y = mean_val)) +
  geom_ribbon(aes(ymin = ci_lower, ymax = ci_upper), fill = "royalblue", alpha = 0.2) +
  geom_line(color = "royalblue", size = 1) +
  geom_point(color = "royalblue") +
  scale_x_continuous(breaks = 1:7, labels = rev_labels) +
  labs(title = "Mean trust in government by income bracket",
       subtitle = "Mean and 95% confidence interval",
       x = "Monthly income bracket",
       y = "Mean trust",
       caption = "Source: CREDOC | Note: 1 = Very confident, 4 = Not confident at all") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 30, hjust = 1),
        panel.grid.minor = element_blank())

#### PLOT: SHARE OF TRUSTING RESPONDENTS BY INCOME CATEGORY WITH CI ####
income_prop_stats <- new_data_rev %>%
  group_by(REVTOT7_num, REVTOT7) %>%
  summarise(count = n(),
            prop = sum(CONFGOUV_OUI_NON == "1") / n(),
            .groups = "drop") %>%
  mutate(ci_lower = prop - 1.96 * sqrt((prop * (1 - prop)) / count),
         ci_upper = prop + 1.96 * sqrt((prop * (1 - prop)) / count))

ggplot(income_prop_stats, aes(x = REVTOT7_num, y = prop)) +
  geom_ribbon(aes(ymin = ci_lower, ymax = ci_upper), fill = "hotpink", alpha =0.2) +
  geom_line(color = "hotpink", size = 1) +
  geom_point(color = "hotpink") +
  scale_x_continuous(breaks = 1:7, labels = rev_labels) +
  scale_y_continuous(labels = scales::percent) +
  labs(title = "Share of trusting respondents by income bracket",
       subtitle = "Proportion and 95% confidence interval",
       x = "Monthly income bracket",
       y = "Share of trust") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 30, hjust = 1),
        panel.grid.minor = element_blank())

prop.table(table(new_data$REVTOT7, new_data$conf_dicho), 1)
chisq.test(table(new_data$REVTOT7, new_data$conf_dicho))
# The relationship is clear and monotonic: the share of trusting respondents
# increases steadily with income, from 29.3% for incomes under 900 to 40.2%
# for incomes above 4000. The chi-squared test (p < 2.2e-16) confirms
# statistical significance. Lower-income respondents show markedly less trust
# in government than higher-income ones.

################################################################################
#################### EMPLOYMENT STATUS AND EDUCATION VARIABLES ################
################################################################################

# New binary trust variable:
# 0 if 3 or 4 (no trust)
# 1 if 1 or 2 (high trust)
new_data$conf_dicho <- ifelse(new_data$CONFGOUV <= 2, 1, 0)
freq(new_data$conf_dicho)

freq(new_data$SITUEMP3)
freq(new_data$DIPLOME)

ggplot(new_data, aes(x = DIPLOME, y = conf_dicho)) +
  stat_summary(fun = mean, geom = "bar", width = 0.2) +
  labs(
    x = "Education level",
    y = "Mean trust in government"
  )
# Education level appears to have little influence on trust in government

ggplot(new_data, aes(x = SITUEMP3, y = conf_dicho)) +
  stat_summary(fun = mean, geom = "bar", width = 0.2) +
  labs(
    x = "Employment status",
    y = "Mean trust in government"
  )

prop.table(table(new_data$SITUEMP3, new_data$conf_dicho), 1)
prop.table(table(new_data$DIPLOME, new_data$conf_dicho), 1)
chisq.test(table(new_data$DIPLOME, new_data$conf_dicho))
chisq.test(table(new_data$SITUEMP, new_data$conf_dicho))
# The chi-squared test indicates a statistically significant relationship
# between employment status and trust in government

model <- glm(conf_dicho ~ SITUEMP3 + DIPLOME,
             data = new_data,
             family = binomial)
summary(model)
# Higher education levels are associated with a higher probability of trusting
# the government (coefficient ~0.9)
# Some employment statuses are associated with a slightly lower probability
# of trusting the government (coefficient ~-0.46)

new_data$SITUEMP <- recode(new_data$SITUEMP3,
                           `1` = 3, `2` = 2,
                           `3` = 1)

kable(as.data.frame(freq(new_data$DIPLOME)))
kable(as.data.frame(freq(new_data$SITUEMP)))
freq(new_data$SITUEMP)
plot(new_data$SITUEMP, new_data$conf_dicho)
table(new_data$CONFGOUV, new_data$SITUEMP)
table(new_data$CONFGOUV, new_data$DIPLOME)
table(new_data$ANNEE)

model <- glm(conf_dicho ~ DIPLOME + SITUEMP,
             data = new_data,
             family = binomial)
summary(model)
# Education significantly increases trust, while employment status slightly
# reduces it, though the overall effect remains moderate.
exp(coef(model))
# The effect of education is stronger than that of employment status,
# as shown by the difference in odds ratio magnitudes.
# DIPLOME  -> strong positive effect
# SITUEMP3 -> weak negative effect
# Both -> statistically significant

ggplot(new_data, aes(x = DIPLOME, fill = factor(conf_dicho))) +
  geom_bar(position = "fill") +
  labs(y = "Proportion", fill = "Trust")

ggplot(new_data, aes(x = SITUEMP, fill = factor(conf_dicho))) +
  geom_bar(position = "fill") +
  labs(y = "Proportion", fill = "Trust")

################################################################################
########################## LINEAR AND LOGIT MODELS ############################
################################################################################

modele <- lm(conf_dicho ~ AGE + REVTOT7 + DIPLOME + ANNEE + SITUEMP + SEXE,
             data = new_data)
summary(modele)

modele_logit <- glm(conf_dicho ~ AGE + REVTOT7 + DIPLOME + ANNEE + SITUEMP + SEXE,
                    data = new_data)
summary(modele_logit)
exp(coef(modele_logit))

library(lmtest)
bptest(modele)
