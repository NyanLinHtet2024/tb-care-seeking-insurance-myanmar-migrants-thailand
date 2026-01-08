############################################################
# Analysis: Health insurance and TB care-seeking intentions
# Myanmar migrant workers, Southern Thailand
# Data not publicly shared due to ethical restrictions
############################################################

# Load libraries
library(epicalc)
library(dplyr)
library(here)

# ----------------------------------------------------------
# Load data
# ----------------------------------------------------------
# NOTE:
# The dataset is not included in this repository due to
# ethical and confidentiality considerations.
# Replace the file path below with your local data location.

dat <- read.csv(
  here("data", "data_clean.csv"),
  stringsAsFactors = FALSE
)

# ----------------------------------------------------------
# Table 1: Participant characteristics
# ----------------------------------------------------------

dat <- dat %>%
  mutate(
    sex = factor(
      a1,
      levels = c("1", "2", "99"),
      labels = c("Male", "Female", "Prefer not to say")
    ),

    age = ifelse(a3 == 999, NA, a3),
    age.group = factor(
      ifelse(age <= 30, "≤30", ">30"),
      levels = c("≤30", ">30")
    ),

    income = factor(
      a12,
      levels = c("2", "3", "4", "5", "99"),
      labels = c(
        "5,000–9,999 Baht",
        "10,000–14,999 Baht",
        "15,000–19,999 Baht",
        "20,000 Baht and above",
        "Prefer not to say"
      )
    ),

    edu.lvl = factor(
      case_when(
        a8 == "1" ~ "Non-formal education",
        a8 %in% c("2", "3") ~ "Primary education",
        a8 %in% c("4", "5", "6", "7") ~ "Secondary education",
        a8 %in% c("8", "9") ~ "Post-secondary education",
        a8 == "99" ~ "Prefer not to say",
        TRUE ~ NA_character_
      ),
      levels = c(
        "Non-formal education",
        "Primary education",
        "Secondary education",
        "Post-secondary education",
        "Prefer not to say"
      )
    ),

    marital = factor(
      a5,
      levels = c("1", "2", "3", "4", "5", "99"),
      labels = c(
        "Single",
        "Married",
        "Divorced",
        "Widower/Widow",
        "Separated",
        "Prefer not to say"
      )
    ),

    dur.stay = 2025 - a13,
    dur.stay.gp = factor(
      case_when(
        a13 == 9999 ~ "Prefer not to say",
        dur.stay <= 5 ~ "≤5 years",
        TRUE ~ ">5 years"
      ),
      levels = c("≤5 years", ">5 years", "Prefer not to say")
    ),

    tb.history = factor(
      d2,
      levels = c("1", "0", "99"),
      labels = c(
        "Yes, I have/have been treated",
        "No, I haven't",
        "Prefer not to say"
      )
    ),

    h.insurance = factor(
      a15a,
      levels = c("1", "0", "99"),
      labels = c("Yes", "No", "Prefer not to say")
    ),

    intention.care = factor(
      case_when(
        f1 >= 3 & f1 <= 5 ~ "Seek formal healthcare",
        f1 == 88 ~ "Not sure",
        f1 == 99 ~ "Prefer not to say",
        TRUE ~ "Did not seek formal healthcare"
      ),
      levels = c(
        "Seek formal healthcare",
        "Did not seek formal healthcare",
        "Not sure",
        "Prefer not to say"
      )
    ),

    intention.stay = factor(
      f3,
      levels = c("1", "0", "88", "99"),
      labels = c("Yes", "No", "Not sure", "Prefer not to say")
    )
  )

# Table 1 output
tableStack(
  c(sex, age.group, income, edu.lvl, marital, dur.stay.gp,
    tb.history, h.insurance, intention.care, intention.stay),
  by = "none",
  dataFrame = dat,
  total = TRUE
)

# ----------------------------------------------------------
# Table 2: Insurance vs intention to seek TB care
# ----------------------------------------------------------

dat2 <- dat %>%
  filter(
    h.insurance != "Prefer not to say",
    intention.care %in% c("Seek formal healthcare",
                          "Did not seek formal healthcare")
  ) %>%
  droplevels()

tableStack(intention.care, by = h.insurance, dataFrame = dat2, total = TRUE)

glm_crude <- glm(intention.care ~ h.insurance,
                 data = dat2, family = binomial)

exp(cbind(OR = coef(glm_crude), confint(glm_crude)))

glm_adj <- glm(
  intention.care ~ h.insurance + age.group + sex + income +
    edu.lvl + marital + dur.stay.gp + tb.history,
  data = dat2,
  family = binomial
)

exp(cbind(OR = coef(glm_adj), confint(glm_adj)))

# ----------------------------------------------------------
# Table 3: Insurance vs intention to complete TB treatment
# ----------------------------------------------------------

dat3 <- dat %>%
  filter(
    h.insurance != "Prefer not to say",
    intention.stay %in% c("Yes", "No")
  ) %>%
  droplevels()

tableStack(intention.stay, by = h.insurance, dataFrame = dat3, total = TRUE)

glm_crude2 <- glm(intention.stay ~ h.insurance,
                  data = dat3, family = binomial)

exp(cbind(OR = coef(glm_crude2), confint(glm_crude2)))

glm_adj2 <- glm(
  intention.stay ~ h.insurance + age.group + sex + income +
    edu.lvl + marital + dur.stay.gp + tb.history,
  data = dat3,
  family = binomial
)

exp(cbind(OR = coef(glm_adj2), confint(glm_adj2)))

# ----------------------------------------------------------
# Sensitivity analyses (Tables 4 & 5)
# ----------------------------------------------------------

dat_sens <- dat %>%
  mutate(
    h.insurance.sen = factor(
      ifelse(h.insurance == "Yes", "Yes", "No"),
      levels = c("Yes", "No")
    ),
    intention.care.sen = factor(
      ifelse(intention.care == "Seek formal healthcare",
             "Seek formal healthcare",
             "Did not seek formal healthcare"),
      levels = c("Seek formal healthcare",
                 "Did not seek formal healthcare")
    ),
    intention.stay.sen = factor(
      ifelse(intention.stay == "Yes", "Yes", "No"),
      levels = c("Yes", "No")
    )
  )

# Sensitivity: care seeking
tableStack(intention.care.sen, by = h.insurance.sen,
           dataFrame = dat_sens, total = TRUE)

glm_sens_care <- glm(
  intention.care.sen ~ h.insurance.sen + age.group + sex +
    income + edu.lvl + marital + dur.stay.gp + tb.history,
  data = dat_sens,
  family = binomial
)

exp(cbind(OR = coef(glm_sens_care), confint(glm_sens_care)))

# Sensitivity: treatment completion
tableStack(intention.stay.sen, by = h.insurance.sen,
           dataFrame = dat_sens, total = TRUE)

glm_sens_stay <- glm(
  intention.stay.sen ~ h.insurance.sen + age.group + sex +
    income + edu.lvl + marital + dur.stay.gp + tb.history,
  data = dat_sens,
  family = binomial
)

exp(cbind(OR = coef(glm_sens_stay), confint(glm_sens_stay)))
