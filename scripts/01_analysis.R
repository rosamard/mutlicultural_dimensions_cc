library(tidyverse)
library(haven)
library(car)       # Type III omnibus tests, matching SPSS GLM
library(emmeans)   # estimated marginal means, Bonferroni pairwise comparisons
library(psych)     # Cronbach's alpha
library(broom)     # tidy parameter tables


# ---- 1. Import -------------------------------------------------------
survey <- read_sav("Multicultural Perspectives 2.0_May 16, 2026_07.14.sav (CLEAN - COMBINED)).sav")    # <-- edit path if needed
s <- zap_labels(survey)

stopifnot(nrow(s) == 382)                # already the cleaned sample


# ---- 2. Reliability of the outcome scales ----------------------------
behav_items  <- c("energy", "meat", "travel", "seek",
                  "talk", "sign", "contact", "donate")
policy_items <- c("coal", "gas", "renewables")

alpha_behav  <- psych::alpha(s[behav_items])
alpha_policy <- psych::alpha(s[policy_items])

cat("Cronbach's alpha, behaviour (reported .911):", round(alpha_behav$total$raw_alpha, 3), "\n")
cat("Cronbach's alpha, policy    (reported .90): ", round(alpha_policy$total$raw_alpha, 3), "\n")


# ---- 3. Check the standardised variables -----------------------------
# The SPSS models used z-scored outcomes and z-scored identity salience.
# These should all return TRUE (z-scores computed on all available cases).
all.equal(as.numeric(scale(s$dv.behaviour)),      s$Zdv.behaviour,      check.attributes = FALSE)
all.equal(as.numeric(scale(s$dv.policy)),         s$Zdv.policy,         check.attributes = FALSE)
all.equal(as.numeric(scale(s$identity_salience)), s$Zidentity_salience, check.attributes = FALSE)

## levels for these variables
#Do you stay in contact with any family or communities overseas?
#Yes, very often;
#Yes, sometimes; 
#Yes, rarely;
# No, never;
# Not applicable

#Do you currently send money or support to any family overseas?
#Yes, regularly; 
#Yes, occasionally; 
#No; 
#Prefer not to say; 
#Not sure

#Into one categorical for analysis purposes:

#neither overseas contact nor family support (0), 
#ocial contact only (1), 
#financial or material support only (2), and 
#both social contact and family support (3).

survey %>% count(home_contact, home_support, transnational_connections)
s %>% count(home_contact, home_support, transnational_connections) 
s |> filter(is.na(home_support))

s |> count(abtsi, indigenous, aboriginal)

### recode the transnational variable
s_2 <- s |> 
  mutate(transnational_recoded = case_when(
    home_contact %in% 1:3 & home_support %in% 1:2 ~ 3, #both
    home_contact %in% 1:3 & home_support == 3 ~ 1, #social contact only
    home_contact == 4 & home_support %in% 1:2 ~ 2, #support only
    home_contact == 4 & home_support == 3 ~ 0, #neither
    TRUE ~ NA_real_
  ),
  set_variable_labels(transnational_recoded = ))
s_2 %>% count(home_contact, home_support, transnational_recoded) 
View(survey |> count(english.l,arabic,mandarin, cantonese, vietnamese.l,
               korean.l, hindi, punjabi, tagalog, spanish.l, 
               nepali, greek.l, italian.l, other.l, language.text, 
               language_count, multilingual_flag, language_profile))
#okay language is good
survey |> count(religion.b, religion.text)

names(survey)
#check other recoded variables are correct
survey |> count(migration_history)


# ---- 4. Prepare predictors -------------------------------------------
# In R the FIRST factor level is the reference category.
d <- s_2 %>%
  mutate(
    # There is one non-binary response, I've kept it as is for now, but might turn this into a binary variable
    gender_f = case_when(gender == 2 ~ "Woman",
                         gender %in% c(1,3) ~ "Not Woman",
                         TRUE ~ NA_character_) |> 
                         factor(levels = c("Woman", "Not Woman")),
    migration_f = factor(migration_history, levels = 1:4,
                         labels = c("First generation", "1.5 generation",
                                    "Second generation", "Third generation")),
    language_f = factor(language_profile, levels = 0:2,
                        labels = c("English only", "English plus other",
                                   "English not selected")),
    # using the recoded variable 
    transnational_f = factor(transnational_recoded, levels = 0:3,
                             labels = c("Neither", "Social contact only",
                                        "Support only", "Both")),
    # SPSS reference = last category (No)
    religion_f = factor(religion.b, levels = c(2, 1), labels = c("No", "Yes")))

d |> count(gender, gender_f)

barrier_vars <- c("barrier_busy01", "barrier_unsure01", "barrier_know01",
                  "barrier_cost01", "barrier_culture01", "barrier_late01",
                  "barrier_mind01", "barrier_eff01", "barrier_priority01",
                  "barrier_concern01", "barrier_political01", "barrier_enough01")

#Add a binary covariate so that
# Aboriginal and Torres Strait Islander participants are distinguished from
# other participants (16 of the 29 "third generation" respondents identify
# as Aboriginal).
#
# Variable choice:
#  abtsi, the demographic identification question.
#     1-3 = Aboriginal and/or Torres Strait Islander, 4 = No,
#     5 = Prefer not to say -> missing (2 people, dropped from the models).

d <- d %>%
  mutate(
    atsi_f = factor(case_when(abtsi %in% 1:3 ~ "Yes",
                              abtsi == 4     ~ "No",
                              TRUE           ~ NA_character_),
                    levels = c("No", "Yes")))
d |> count(abtsi, atsi_f)

# How the group is distributed across migration history
table(atsi = d$atsi_f, migration = d$migration_f, useNA = "ifany")

#    migration
#atsi   First generation 1.5 generation Second generation Third generation <NA>
#  No                136             66               144               12    2
#  Yes                 1              0                 2               17    0
#  <NA>                2              0                 0                0    0


#The cultural predictors included migration history, 
#language profile,
# cultural identity salience,
# cultural heritage connectedness,
# Australian cultural connectedness, and 
#transnational social connections and family support. 
#Migration history, language profile and transnational connections
# were treated as categorical predictors,
# while cultural identity salience and cultural connectedness
# measures were treated as continuous predictors. 
#Gender was included as a categorical control variable and age
# as a continuous covariate.
cultural_preds <- c("age", "gender_f", "migration_f", "language_f",
                    "Zidentity_salience", "culture_connect", "aus_culture",
                    "transnational_f", "religion_f")
extended_preds <- c(cultural_preds, barrier_vars)

## for the model
#For regression analyses, the four-category variable 
#was dummy-coded into three binary variables, using participants 
#who reported neither overseas contact nor family 
#support as the reference category. The dummy variables 
#represented social contact only, financial or material support only,
# and both social contact and family support.

View(survey |> count(barrier_busy01, barrier_unsure01, barrier_know01,
               barrier_cost01, barrier_culture01, barrier_late01,
               barrier_mind01, barrier_eff01, barrier_priority01,
               barrier_concern01, barrier_political01, barrier_enough01))

#two models, response variables: 
#(i) climate-related behavioural intentions and 
#(ii) support for climate-related energy policies. 
#Separate general linear models were conducted for each outcome. 
#Age and gender were included as covariates in all models


# four models plus the covariate (reference = not Aboriginal/TSI)
m_beh_1a <- lm(reformulate(c(cultural_preds, "atsi_f"), "Zdv.behaviour"), data = d)
m_pol_1a <- lm(reformulate(c(cultural_preds, "atsi_f"), "Zdv.policy"), data = d)
m_beh_2a <- lm(reformulate(c(extended_preds, "atsi_f"), "Zdv.behaviour"), data = d)
m_pol_2a <- lm(reformulate(c(extended_preds, "atsi_f"), "Zdv.policy"), data = d)
summary(m_beh_1a)

install.packages("sjPlot")
library(sjPlot)
labels <- c("age" = "Age",
            "gender_fNot woman" = "Gender: not woman (ref. woman)",
            "migration_f1.5 generation" = "1.5 generation (ref. first)",
            "migration_fSecond generation" = "Second generation",
            "migration_fThird generation" = "Third generation",
            "language_fEnglish plus other" = "English plus other (ref. English only)",
            "language_fEnglish not selected" = "English not selected",
            "Zidentity_salience" = "Cultural identity salience (z)",
            "culture_connect" = "Heritage connectedness",
            "aus_culture" = "Australian connectedness",
            "transnational_fSocial contact only" = "Social contact only (ref. neither)",
            "transnational_fBoth" = "Contact and support",
            "atsi_fYes" = "Aboriginal and/or Torres Strait Islander",
            "religion_fYes" = "Religion: yes (ref. no)")

tab_model(m_beh_1a,
          dv.labels = c("Behaviour"),
          show.se = TRUE, show.stat = TRUE, pred.labels = labels)

tab_model(m_pol_1a,
          dv.labels = c("Policy"),
          show.se = TRUE, show.stat = TRUE, pred.labels = labels)
summary(m_pol_1a)

tab_model(m_beh_2a,
          dv.labels = c("Behaviour"),
          show.se = TRUE, show.stat = TRUE, pred.labels = labels)
summary(m_beh_2a)

tab_model(m_pol_2a,
          dv.labels = c("Policy"),
          show.se = TRUE, show.stat = TRUE, pred.labels = labels)
summary(m_pol_2a)

##omnibus tests
#### function for bonferroni tests
pairwise_bonf <- function(m, factor_name) {
  cat("\n-- Bonferroni pairwise comparisons:", factor_name, "--\n")
  mf <- model.frame(m)[-1]                       # predictors, model sample only
  num_vars <- names(mf)[sapply(mf, is.numeric)]
  at_means <- lapply(mf[num_vars], mean)
  emmeans(m, specs = factor_name, at = at_means) %>%
    pairs(adjust = "bonferroni") %>%
    summary(infer = TRUE) %>%
    print()
}

car::Anova(m_beh_1a, type = 3)
pairwise_bonf(m_beh_1a, "gender_f")
pairwise_bonf(m_beh_1a, "transnational_f")


car::Anova(m_pol_1a, type = 3)
pairwise_bonf(m_pol_1a, "language_f")
pairwise_bonf(m_pol_1a, "migration_f")


##omnibus tests
car::Anova(m_beh_2a, type = 3)
broom::tidy(m_beh_2a) |> dplyr::filter(grepl("barrier", term))
pairwise_bonf(m_beh_2a, "gender_f")
pairwise_bonf(m_beh_2a, "transnational_f")
pairwise_bonf(m_beh_2a, "aus_culture")
pairwise_bonf(m_beh_2a, "barrier_busy01")
pairwise_bonf(m_beh_2a, "barrier_unsure01")
pairwise_bonf(m_beh_2a, "barrier_eff01")
pairwise_bonf(m_beh_2a, "barrier_concern01")
broom::glance(m_beh_2a)
broom::tidy(m_beh_2a) |> dplyr::filter(term %in% c("Zidentity_salience", "aus_culture"))

car::Anova(m_pol_2a, type = 3)
pairwise_bonf(m_pol_2a, "gender_f")
pairwise_bonf(m_pol_2a, "language_f")
pairwise_bonf(m_pol_2a, "migration_f")
pairwise_bonf(m_pol_2a, "migration_f")
broom::glance(m_pol_2a)
 
broom::tidy(m_pol_2a) |> dplyr::filter(term %in% c("barrier_concern01", "barrier_enough01"))

names(s_2)
s_2 |> count(language.text, language_count, multilingual_flag)
s_2 |> filter(multilingual_flag == 1) |> 
  select(69:85) |> View()
