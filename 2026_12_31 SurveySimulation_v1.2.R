setwd("C:/Users/Guillermo/Dropbox/UC3M/B1_Course1/B1_SocAn_RD_Paper/A3_Analyses")

library(tidyverse)
library(lmtest)
library(sandwich)
library(openxlsx)
library(lmerTest)

# Data
##----------------------------------------------------------
data_path <- '2026_12_23_Simulated_Survey_Responses.csv'
survey_data <- read.csv(data_path, fileEncoding = 'UTF-8-BOM',
                        na.strings = c('', 'NA', 'No sabe / Prefiere no responder'))

survey_data <- survey_data %>%
  filter(between(q1, 18, 120), q2 == 'Sí', q3 == 'Vox')

# One observation per respondent, for the EQI-style analysis.
vox <- survey_data %>%
  select(session_id, q1:q18, municipality_population) %>%
  distinct(session_id, .keep_all = TRUE) %>%
  transmute(
    session_id,
    agrees_elections_fair = case_when(
      q9 %in% 1:2 ~ 1,
      q9 %in% 3:4 ~ 0
    ),
    trust = if_else(q10 %in% 1:10, q10, NA_real_),
    equal_education = if_else(q11 %in% 1:4, 5 - q11, NA_real_),
    equal_health = if_else(q12 %in% 1:4, 5 - q12, NA_real_),
    equal_police = if_else(q13 %in% 1:4, 5 - q13, NA_real_),
    less_private_advantage = if_else(q14 %in% 1:10, 11 - q14, NA_real_),
    social_media = factor(
      case_when(
        q15 %in% 1:3 ~ '4 hours or less',
        q15 %in% 4:5 ~ 'More than 4 hours'
      ),
      levels = c('4 hours or less', 'More than 4 hours')
    ),
    exposure = if_else(q16 %in% 0:7, q16, NA_real_),
    gender = factor(q4, levels = 1:2, labels = c('Male', 'Female')),
    age = if_else(between(q1, 18, 120), q1, NA_real_),
    education = factor(q5, levels = 1:5),
    # Spain's eight income categories in EQI24 (D4RECODE 104–111).
    income = cut(as.numeric(q6),
                 breaks = c(0, 500, 1000, 1500, 2000, 2500, 3000, 5000, Inf),
                 labels = 104:111, right = FALSE),
    # Municipality population: simulated lookup, not official INE figures.
    population = cut(municipality_population,
                     breaks = c(0, 10000, 100000, 1000001, Inf),
                     labels = 1:4, right = FALSE),
    province = q7,
    municipality = q8,
    previous_video = q18
  )

# Use the same respondents in all four baseline models.
# No imputation needed for this complete simulated dataset.
vox_models <- vox %>%
  filter(if_all(c(agrees_elections_fair, trust, equal_education, equal_health,
                  equal_police, less_private_advantage, social_media, gender,
                  age, education, income, population), ~ !is.na(.x)))

# Models among Vox supporters
##----------------------------------------------------------
# Linear probability models, as in the EQI analysis.
# No survey weights are available for this simulated panel.
# Coefficients are reported with heteroskedasticity-robust standard errors.

vox_perceptions <- lm(
  agrees_elections_fair ~ trust + equal_education + equal_health +
    equal_police + less_private_advantage,
  data = vox_models
)

vox_social <- lm(agrees_elections_fair ~ social_media, data = vox_models)

vox_all <- lm(
  agrees_elections_fair ~ trust + equal_education + equal_health +
    equal_police + less_private_advantage + social_media,
  data = vox_models
)

vox_full <- lm(
  agrees_elections_fair ~ trust + equal_education + equal_health + equal_police +
    less_private_advantage + social_media + gender + age + education + income +
    population,
  data = vox_models
)

print(coeftest(vox_perceptions, vcov. = vcovHC(vox_perceptions, type = 'HC3')))
print(coeftest(vox_social, vcov. = vcovHC(vox_social, type = 'HC3')))
print(coeftest(vox_all, vcov. = vcovHC(vox_all, type = 'HC3')))
print(coeftest(vox_full, vcov. = vcovHC(vox_full, type = 'HC3')))

# Regression table
##----------------------------------------------------------
background_labels <- c(
  gender = 'Gender', age = 'Age', education = 'Education',
  income = 'Income', population = 'Settlement size'
)

model_column <- function(model, rows) {
  results <- coeftest(model, vcov. = vcovHC(model, type = 'HC3'))
  row <- match(rows, rownames(results))
  p <- results[row, 4]
  stars <- ifelse(p < 0.01, '**', ifelse(p < 0.05, '*', ''))
  cells <- sprintf('%.3f%s (%.3f)', results[row, 1], stars, results[row, 2])
  cells[is.na(row)] <- ''
  controls <- all(names(background_labels) %in% attr(terms(model), 'term.labels'))
  c(cells, ifelse(controls, 'Yes', 'No'), nobs(model))
}

predictor_labels <- c(
  trust = 'Interpersonal trust',
  equal_education = 'Equal treatment in education',
  equal_health = 'Equal treatment in health care',
  equal_police = 'Equal treatment by police',
  less_private_advantage = 'Less corruption for private advantage',
  'social_mediaMore than 4 hours' = 'Social media: more than 4 hours'
)

vox_rows <- names(predictor_labels)
table_labels <- c(unname(predictor_labels), 'Background controls', 'Observations')

vox_table <- data.frame(
  Variable = table_labels,
  'Perceptions' = model_column(vox_perceptions, vox_rows),
  'Social media' = model_column(vox_social, vox_rows),
  'All predictors' = model_column(vox_all, vox_rows),
  'All predictors + controls' = model_column(vox_full, vox_rows),
  check.names = FALSE
)

print(vox_table, row.names = FALSE)

# Save regression tables
##----------------------------------------------------------
save_tables <- function(tables, file) {
  wb <- createWorkbook()
  modifyBaseFont(wb, fontName = 'Times New Roman', fontSize = 12)
  
  header_style <- createStyle(
    textDecoration = 'bold',
    border = 'bottom',
    halign = 'left'
  )
  
  for (sheet in names(tables)) {
    addWorksheet(wb, sheet, gridLines = TRUE)
    writeData(wb, sheet, tables[[sheet]], headerStyle = header_style)
    addStyle(wb, sheet, createStyle(halign = 'left'),
             rows = 2:(nrow(tables[[sheet]]) + 1),
             cols = seq_len(ncol(tables[[sheet]])),
             gridExpand = TRUE, stack = TRUE)
    freezePane(wb, sheet, firstRow = TRUE)
  }
  
  saveWorkbook(wb, file, overwrite = TRUE)
}

model_table <- function(model) {
  as.data.frame(coef(summary(model))) %>%
    rownames_to_column('Variable') %>%
    mutate(
      lower_95 = Estimate - qt(0.975, df) * `Std. Error`,
      upper_95 = Estimate + qt(0.975, df) * `Std. Error`
    )
}

# Survey
##----------------------------------------------------------
# Center trust before joining the repeated ratings.
vox <- vox %>%
  mutate(
    trust_centered = trust - mean(trust, na.rm = TRUE),
    high_social_media = if_else(social_media == 'More than 4 hours', 1, 0)
  )

experiment <- survey_data %>%
  select(session_id, hypothesis, item_id, condition, credibility_A) %>%
  filter(hypothesis %in% c('h1', 'h2'), credibility_A %in% 0:10) %>%
  left_join(vox, by = 'session_id') %>%
  mutate(
    session_id = factor(session_id),
    item_id = factor(item_id)
  )

h1 <- experiment %>%
  filter(hypothesis == 'h1', !is.na(trust_centered), condition %in% c('community', 'unknown')) %>%
  mutate(community_sender = if_else(condition == 'community', 1, 0))

h2 <- experiment %>%
  filter(hypothesis == 'h2', !is.na(high_social_media), condition %in% c('high', 'low')) %>%
  mutate(high_endorsement = if_else(condition == 'high', 1, 0))

print(bind_rows(h1, h2) %>% count(hypothesis, condition))

# H1: Community acquaintance
##----------------------------------------------------------
h1_interaction <- lmerTest::lmer(
  credibility_A ~ community_sender * trust_centered +
    item_id + (1 | session_id),
  data = h1
)

print(summary(h1_interaction))

# H2: Social media endorsement
##----------------------------------------------------------
h2_interaction <- lmerTest::lmer(
  credibility_A ~ high_endorsement * high_social_media +
    item_id + (1 | session_id),
  data = h2
)

print(summary(h2_interaction))

# Export regression tables to Excel
##----------------------------------------------------------
h1_table <- model_table(h1_interaction)
h2_table <- model_table(h2_interaction)

save_tables(
  list(
    'Vox supporters' = vox_table,
    'H1' = h1_table,
    'H2' = h2_table
  ),
  'ElectoralFairness_SimulatedSurvey_models.xlsx'
)
