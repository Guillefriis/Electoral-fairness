setwd("C:/Users/Guillermo/Dropbox/UC3M/B1_Course1/B1_SocAn_RD_Paper/A3_Analyses")

library(tidyverse)
library(survey)
library(mice)
library(sf)
library(patchwork)

# Data
##----------------------------------------------------------
data_path <- 'C:/Users/Guillermo/Dropbox/UC3M/B1_Course1/B1_SocAn_RD_Paper/A0_Data/EQI_2024/qog_eqi_ind_24.csv'
survey_data <- read.csv(data_path, na.strings = c('', 'NA'))

# Combine island codes into their provinces.
province_code <- function(code) {
  case_when(
    code %in% c('ES531', 'ES532', 'ES533') ~ 'ES53',
    code %in% c('ES704', 'ES705', 'ES708') ~ 'ES701',
    code %in% c('ES703', 'ES706', 'ES707', 'ES709') ~ 'ES702',
    TRUE ~ code
  )
}

cabinets <- tibble::tribble(
  ~region, ~cabinet,
  'ES11', 'PP',
  'ES12', 'PSOE + Convocatoria por Asturies',
  'ES13', 'PP',
  'ES21', 'PNV + PSE-EE',
  'ES22', 'PSN-PSOE + Geroa Bai + Contigo-Zurekin',
  'ES23', 'PP',
  'ES24', 'PP + Vox',
  'ES30', 'PP',
  'ES41', 'PP + Vox',
  'ES42', 'PSOE',
  'ES43', 'PP + Vox',
  'ES51', 'ERC',
  'ES52', 'PP + Vox',
  'ES53', 'PP',
  'ES61', 'PP',
  'ES62', 'PP + Vox',
  'ES70', 'CC + PP + AHI'
)

spain <- survey_data %>%
  filter(country %in% c('6', 'Spain')) %>%
  transmute(
    agrees_elections_fair = case_when(
      Q13 %in% 1:2 ~ 1,
      Q13 %in% 3:4 ~ 0
    ),
    party = factor(
      Q22, levels = c(43, 42, 45, 44, 46, 998),
      labels = c('PSOE', 'PP', 'Vox', 'Sumar/Unidas Podemos',
                 'Regional parties', 'Other parties')
    ),
    trust = if_else(Q23_2 %in% 1:10, Q23_2, NA_real_),
    equal_education = if_else(Q10 %in% 1:4, 5 - Q10, NA_real_),
    equal_health = if_else(Q11 %in% 1:4, 5 - Q11, NA_real_),
    equal_police = if_else(Q12 %in% 1:4, 5 - Q12, NA_real_),
    less_private_advantage = if_else(Q17_2 %in% 1:10, 11 - Q17_2, NA_real_),
    social_media = factor(
      case_when(
        D7 %in% 1:3 ~ '4 hours or less',
        D7 %in% 4:5 ~ 'More than 4 hours'
      ),
      levels = c('4 hours or less', 'More than 4 hours')
    ),
    gender = factor(D1, levels = 1:2, labels = c('Male', 'Female')),
    age = if_else(between(D2, 18, 120) & D2 != 99, D2, NA_real_),
    education = factor(D3, levels = 1:5),
    income = factor(D4RECODE, levels = 104:111),
    population = factor(D9, levels = 1:4),
    region = na_if(as.character(NUTS2_code), ''),
    province = province_code(na_if(as.character(NUTS3_code), '')),
    province_name = case_when(
      province == 'ES53' ~ 'Illes Balears',
      province == 'ES701' ~ 'Las Palmas',
      province == 'ES702' ~ 'Santa Cruz de Tenerife',
      TRUE ~ as.character(NUTS3_name)
    ),
    weight = Dweight * PSweight_o
  ) %>%
  filter(!is.na(agrees_elections_fair), !is.na(party), !is.na(region),
         is.finite(weight), weight > 0) %>%
  left_join(cabinets, by = 'region')

# Fill missing predictors once
##----------------------------------------------------------
imputation_data <- spain %>%
  select(agrees_elections_fair, party, region, trust, equal_education, equal_health,
         equal_police, less_private_advantage, social_media, gender, age, education,
         income, population) %>%
  mutate(region = factor(region))

imputed <- mice(imputation_data, m = 1, method = 'pmm', maxit = 5, seed = 3232,
                printFlag = FALSE)
completed <- complete(imputed)
spain[names(completed)] <- completed

# Use the same respondents in all models.
spain <- spain[complete.cases(completed), ]
options(survey.lonely.psu = 'adjust', survey.adjust.domain.lonely = TRUE)
national <- svydesign(ids = ~1, strata = ~region, weights = ~weight, data = spain)
vox <- subset(national, party == 'Vox')

## National models
##----------------------------------------------------------
# Linear probability models. For example, 0.06 means 6 percentage points.
# Reference party: PSOE. Reference for social media: 4 hours or less.

party_only <- svyglm(agrees_elections_fair ~ party, design = national)

party_perceptions <- svyglm(
  agrees_elections_fair ~ party + trust + equal_education + equal_health +
    equal_police + less_private_advantage,
  design = national
)

social_only <- svyglm(agrees_elections_fair ~ social_media, design = national)

national_all <- svyglm(
  agrees_elections_fair ~ party + trust + equal_education + equal_health +
    equal_police + less_private_advantage + social_media,
  design = national
)

party_background <- svyglm(
  agrees_elections_fair ~ party + gender + age + education + income + population,
  design = national
)

party_perceptions_background <- svyglm(
  agrees_elections_fair ~ party + trust + equal_education + equal_health +
    equal_police + less_private_advantage + gender + age + education + income +
    population,
  design = national
)

social_background <- svyglm(
  agrees_elections_fair ~ social_media + gender + age + education + income + population,
  design = national
)

national_full <- svyglm(
  agrees_elections_fair ~ party + trust + equal_education + equal_health +
    equal_police + less_private_advantage + social_media + gender + age + education +
    income + population,
  design = national
)

print(summary(party_only))
print(summary(party_perceptions))
print(summary(social_only))
print(summary(national_all))
print(summary(party_background))
print(summary(party_perceptions_background))
print(summary(social_background))
print(summary(national_full))

# Models among Vox supporters
##----------------------------------------------------------
vox_perceptions <- svyglm(
  agrees_elections_fair ~ trust + equal_education + equal_health +
    equal_police + less_private_advantage,
  design = vox
)

vox_social <- svyglm(agrees_elections_fair ~ social_media, design = vox)

vox_all <- svyglm(
  agrees_elections_fair ~ trust + equal_education + equal_health +
    equal_police + less_private_advantage + social_media,
  design = vox
)

vox_full <- svyglm(
  agrees_elections_fair ~ trust + equal_education + equal_health + equal_police +
    less_private_advantage + social_media + gender + age + education + income +
    population,
  design = vox
)

print(summary(vox_perceptions))
print(summary(vox_social))
print(summary(vox_all))
print(summary(vox_full))

# Regression tables
##----------------------------------------------------------
background_labels <- c(
  gender = 'Gender', age = 'Age', education = 'Education',
  income = 'Income', population = 'Settlement size'
)

# Predictor rows show coefficients and standard errors.
# A single row indicates inclusion of all background controls.

model_column <- function(model, rows) {
  results <- coef(summary(model))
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

national_rows <- c('partyVox', names(predictor_labels))
vox_rows <- names(predictor_labels)

table_labels <- c(
  unname(predictor_labels),
  'Background controls',
  'Observations'
)

national_table <- data.frame(
  Variable = c('Vox (ref. PSOE)', table_labels),
  'Party' = model_column(party_only, national_rows),
  'Party + perceptions' = model_column(party_perceptions, national_rows),
  'Social media' = model_column(social_only, national_rows),
  'All predictors' = model_column(national_all, national_rows),
  'Party + controls' = model_column(party_background, national_rows),
  'Party + perceptions + controls' = model_column(party_perceptions_background, national_rows),
  'Social media + controls' = model_column(social_background, national_rows),
  'All predictors + controls' = model_column(national_full, national_rows),
  check.names = FALSE
)

vox_table <- data.frame(
  Variable = table_labels,
  'Perceptions' = model_column(vox_perceptions, vox_rows),
  'Social media' = model_column(vox_social, vox_rows),
  'All predictors' = model_column(vox_all, vox_rows),
  'All predictors + controls' = model_column(vox_full, vox_rows),
  check.names = FALSE
)

print(national_table, row.names = FALSE)
print(vox_table, row.names = FALSE)

# Export regression tables to Excel
##----------------------------------------------------------
library(openxlsx)

wb <- createWorkbook()
modifyBaseFont(wb, fontName = 'Times New Roman', fontSize = 12)

addWorksheet(wb, 'All respondents')
addWorksheet(wb, 'Vox supporters')

header_style <- createStyle(
  textDecoration = 'bold',
  border = 'bottom',
  halign = 'left'
)

write_table <- function(wb, sheet, data) {
  writeData(wb, sheet, data, headerStyle = header_style)
  addStyle(wb, sheet, createStyle(halign = 'left'),
           rows = 2:(nrow(data) + 1), cols = seq_len(ncol(data)),
           gridExpand = TRUE, stack = TRUE)
  freezePane(wb, sheet, firstRow = TRUE)
}

write_table(wb, 'All respondents', national_table)
write_table(wb, 'Vox supporters', vox_table)

saveWorkbook(wb, 'ElectoralFairness_2024_models.xlsx', overwrite = TRUE)

# Coefficients among Vox supporters
##----------------------------------------------------------
vox_coefficients <- coef(summary(vox_full))
vox_intervals <- confint(vox_full)
shown <- intersect(names(predictor_labels), rownames(vox_coefficients))

coefficient_data <- data.frame(
  term = factor(predictor_labels[shown], levels = rev(predictor_labels)),
  estimate = vox_coefficients[shown, 1],
  lower = vox_intervals[shown, 1],
  upper = vox_intervals[shown, 2]
)

coefficient_plot <- ggplot(coefficient_data, aes(x = estimate, y = term)) +
  geom_vline(xintercept = 0, linetype = 'dashed', color = 'grey60') +
  geom_segment(aes(x = lower, xend = upper, yend = term), color = '#527083') +
  geom_point(color = '#007F75', size = 3) +
  scale_x_continuous(labels = scales::label_number(scale = 100)) +
  labs(title = 'Electoral fairness among Vox supporters',
       subtitle = '2024 · Adjusted estimates and 95% confidence intervals',
       x = 'Difference in agreement (percentage points)', y = NULL) +
  theme_minimal()

print(coefficient_plot)

## Model comparison
AIC(vox_social, vox_perceptions, vox_all, vox_full)

## Export regression tables as PNG
library(gt)
library(webshot2)

table_note <- 'Coefficients (standard errors). Yes/No shows whether a control is included. * p < 0.05, ** p < 0.01.'

national_slide <- national_table |>
  gt(rowname_col = 'Variable') |>
  tab_header(title = 'Electoral fairness in Spain, 2024') |>
  tab_source_note(table_note)

vox_slide <- vox_table |>
  gt(rowname_col = 'Variable') |>
  tab_header(title = 'Electoral fairness among Vox supporters, 2024') |>
  tab_source_note(table_note)

gtsave(national_slide, 'ElectoralFairness_2024_national.png')
gtsave(vox_slide, 'ElectoralFairness_2024_vox.png')

## Variance
r2 <- function(model) {
  1 - model$deviance / model$null.deviance
}

round(c(
  party_only                   = r2(party_only),
  party_perceptions            = r2(party_perceptions),
  social_only                  = r2(social_only),
  national_all                 = r2(national_all),
  party_background             = r2(party_background),
  party_perceptions_background = r2(party_perceptions_background),
  social_background            = r2(social_background),
  national_full                = r2(national_full),
  vox_perceptions              = r2(vox_perceptions),
  vox_social                   = r2(vox_social),
  vox_all                      = r2(vox_all),
  vox_full                     = r2(vox_full)
), 3)

# Observed and predicted agreement by province
##----------------------------------------------------------
min_vox_n <- 20
line_tolerance <- 0.05

## FULL MODEL
# Both averages use the same Vox respondents and survey weights.
vox_data <- vox$variables %>%
  mutate(predicted = as.numeric(fitted(vox_full))) %>%
  filter(grepl('^ES', province), !province %in% c('ES630', 'ES640'))

province_results <- vox_data %>%
  group_by(province, province_name, cabinet) %>%
  summarise(
    n_vox = n(),
    observed = weighted.mean(agrees_elections_fair, weight),
    predicted = weighted.mean(predicted, weight),
    .groups = 'drop'
  ) %>%
  mutate(deviation = observed - predicted)

# The reference is the province with the lowest observed agreement among
# provinces with at least min_vox_n Vox respondents.
province_points <- province_results %>%
  filter(n_vox >= min_vox_n)

reference_case <- province_points %>%
  slice_min(observed, n = 1, with_ties = FALSE)

# Among typical cases, prioritize proximity to the reference case on the x-axis.
comparison_candidates <- province_points %>%
  filter(!province %in% reference_case$province, abs(deviation) <= line_tolerance) %>%
  mutate(predicted_distance = abs(predicted - reference_case$predicted)) %>%
  arrange(predicted_distance, abs(deviation))

# Compare background profiles
background_variables <- names(background_labels)
reference_respondents <- filter(vox_data, province %in% reference_case$province)
age_range <- max(1, diff(range(vox_data$age)))

# For age, compare weighted means as a share of the age range. For factors,
# compare weighted category shares. Zero means identical profiles on that variable.
background_distance <- function(value, weight, reference_value, reference_weight) {
  if (is.factor(value)) {
    shares <- prop.table(xtabs(weight ~ value))
    reference_shares <- prop.table(xtabs(reference_weight ~ reference_value))
    return(sum(abs(shares - reference_shares)) / 2)
  }

  difference <- weighted.mean(value, weight) - weighted.mean(reference_value, reference_weight)
  abs(difference) / age_range
}

profile_distances <- vox_data %>%
  filter(province %in% province_points$province,
         !province %in% reference_case$province) %>%
  group_by(province) %>%
  summarise(
    across(
      all_of(background_variables),
      ~ background_distance(.x, weight, reference_respondents[[cur_column()]],
                            reference_respondents$weight),
      .names = '{.col}_distance'
    ),
    .groups = 'drop'
  ) %>%
  mutate(profile_distance = rowMeans(across(ends_with('_distance'))))

background_ranking <- profile_distances %>%
  left_join(
    select(province_points, province, province_name, n_vox),
    by = 'province'
  ) %>%
  arrange(profile_distance) %>%
  mutate(rank = row_number()) %>%
  select(rank, province_name, n_vox, everything())

print(background_ranking, n = Inf, width = Inf)

# Lower profile distances mean more similar backgrounds; ranking remains based on predicted agreement
comparison_candidates <- comparison_candidates %>%
  left_join(profile_distances, by = 'province') %>%
  relocate(profile_distance, .after = cabinet) %>%
  arrange(predicted_distance, abs(deviation))

print(reference_case, width = Inf)
print(comparison_candidates, n = Inf, width = Inf)

candidates_excel <- comparison_candidates |>
  arrange(predicted_distance, abs(deviation)) |>
  transmute(
    Province = province_name,
    `Regional government` = cabinet,
    `Vox respondents` = n_vox,
    `Profile distance` = round(profile_distance, 3),
    `Observed agreement (%)` = round(100 * observed, 1),
    `Predicted agreement (%)` = round(100 * predicted, 1),
    `Predicted distance from reference (pp)` = round(100 * predicted_distance, 1),
    `Observed minus predicted (pp)` = round(100 * deviation, 1),
    `Gender distance` = round(gender_distance, 3),
    `Age distance` = round(age_distance, 3),
    `Education distance` = round(education_distance, 3),
    `Income distance` = round(income_distance, 3),
    `Settlement size distance` = round(population_distance, 3)
  )

wb <- createWorkbook()
modifyBaseFont(wb, fontName = 'Times New Roman', fontSize = 12)
addWorksheet(wb, 'Candidates', gridLines = TRUE)

addWorksheet(wb, 'Background ranking', gridLines = TRUE)

write_table(wb, 'Candidates', candidates_excel)
write_table(wb, 'Background ranking', background_ranking)

saveWorkbook(wb, 'ElectoralFairness_2024_candidates.xlsx', overwrite = TRUE)

## Plot observed and predicted agreement
province_points <- province_points %>%
  mutate(group = case_when(
    province %in% reference_case$province ~ 'Lowest observed agreement',
    province %in% comparison_candidates$province ~ 'Candidate',
    TRUE ~ 'Other province'
  ))

axis_limits <- range(c(province_points$observed, province_points$predicted))
comparison_band <- tibble(
  predicted = axis_limits,
  lower = predicted - line_tolerance,
  upper = predicted + line_tolerance
)

province_plot <- ggplot(province_points, aes(x = predicted, y = observed)) +
  geom_ribbon(data = comparison_band, aes(x = predicted, ymin = lower, ymax = upper),
              inherit.aes = FALSE, fill = '#DBF0EB') +
  geom_abline(slope = 1, intercept = 0, linetype = 'dashed', color = '#527481') +
  geom_point(aes(color = group), size = 3) +
  geom_text(data = filter(province_points, group != 'Other province'),
            aes(label = province_name), vjust = -0.8, check_overlap = TRUE, size = 3) +
  scale_color_manual(values = c('Lowest observed agreement' = '#184E77',
                                'Candidate' = '#007F75',
                                'Other province' = '#A7B7C0')) +
  scale_x_continuous(labels = scales::label_percent()) +
  scale_y_continuous(labels = scales::label_percent()) +
  coord_equal(xlim = axis_limits, ylim = axis_limits) +
  labs(title = 'Observed and predicted electoral fairness by province',
       subtitle = 'Vox supporters · 2024',
       x = 'Predicted agreement', y = 'Observed agreement', color = NULL,
       caption = 'Shading spans 5 percentage points on either side of the diagonal.') +
  theme_minimal()
print(province_plot)

## Province map
map_file <- tempfile(fileext = '.geojson')
download.file(
  'https://gisco-services.ec.europa.eu/distribution/v2/nuts/geojson/NUTS_RG_03M_2021_3035_LEVL_3.geojson',
  map_file, mode = 'wb', quiet = TRUE
)

province_boundaries <- read_sf(map_file) %>%
  filter(CNTR_CODE == 'ES', !NUTS_ID %in% c('ES630', 'ES640')) %>%
  mutate(province = province_code(NUTS_ID)) %>%
  group_by(province) %>%
  summarise(.groups = 'drop')

province_map_data <- province_boundaries %>%
  left_join(select(province_results, province, n_vox, observed), by = 'province') %>%
  mutate(map_agreement = if_else(n_vox >= min_vox_n, observed, NA_real_))

canary_codes <- c('ES701', 'ES702')

mainland_balearics <- province_map_data %>%
  filter(!province %in% canary_codes) %>%
  st_transform(4326)

canary_islands <- province_map_data %>%
  filter(province %in% canary_codes) %>%
  st_transform(32628)

province_labels <- province_map_data %>%
  filter(!is.na(map_agreement)) %>%
  mutate(label = sprintf('%.0f%%\nn = %d', 100 * map_agreement, n_vox))

st_geometry(province_labels) <- st_point_on_surface(st_geometry(province_labels))

main_labels <- province_labels %>%
  filter(!province %in% canary_codes) %>%
  st_transform(4326)

canary_labels <- province_labels %>%
  filter(province %in% canary_codes) %>%
  st_transform(32628)

agreement_scale <- scale_fill_viridis_c(
  option = 'C',
  limits = c(0, 1),
  breaks = seq(0, 1, by = 0.25),
  labels = scales::label_percent(accuracy = 1),
  na.value = '#E5E8EB',
  name = 'Agree elections are fair'
)

main_map <- ggplot(mainland_balearics) +
  geom_sf(aes(fill = map_agreement), color = 'white', linewidth = 0.35) +
  geom_sf_text(
    data = main_labels, aes(label = label), fun.geometry = identity,
    size = 3, lineheight = 0.9, color = '#202B33'
  ) +
  agreement_scale +
  coord_sf(xlim = c(-11, 5), ylim = c(35, 44), expand = FALSE, datum = NA) +
  labs(
    title = 'Electoral fairness among Vox supporters',
    subtitle = 'Weighted agreement by province · Spain, 2024 survey wave',
    caption = paste0(
      'Gray indicates fewer than ', min_vox_n, ' Vox respondents or no responses.\n',
      'European Quality of Government Index · © EuroGeographics for the administrative boundaries'
    )
  ) +
  theme_void(base_size = 14) +
  theme(
    legend.position = 'bottom',
    legend.key.width = grid::unit(1.5, 'cm'),
    plot.title = element_text(face = 'bold', color = '#253642'),
    plot.subtitle = element_text(color = '#526570', margin = margin(b = 8)),
    plot.caption = element_text(size = 9, color = '#526570', hjust = 0),
    plot.margin = margin(12, 14, 12, 14),
    plot.background = element_rect(fill = 'white', color = NA)
  )

canary_map <- ggplot(canary_islands) +
  geom_sf(aes(fill = map_agreement), color = 'white', linewidth = 0.35) +
  geom_sf_text(
    data = canary_labels, aes(label = label), fun.geometry = identity,
    size = 2.6, lineheight = 0.9, color = '#202B33'
  ) +
  agreement_scale +
  coord_sf(datum = NA) +
  labs(title = 'Canary Islands') +
  theme_void() +
  theme(
    legend.position = 'none',
    plot.title = element_text(size = 10, face = 'bold', color = '#253642'),
    plot.background = element_rect(fill = 'white', color = '#81919A', linewidth = 0.5),
    plot.margin = margin(6, 8, 6, 8)
  )

vox_province_map <- main_map +
  inset_element(canary_map, left = 0.02, bottom = 0.02, right = 0.28, top = 0.21)
print(vox_province_map)

# Sample size for the survey experiment
##----------------------------------------------------------
power_data <- survey_data %>%
  filter(country %in% c('6', 'Spain'), Q22 == 45, Q13 %in% 1:4,
         !is.na(NUTS2_code), NUTS2_code != '',
         is.finite(Dweight * PSweight_o), Dweight * PSweight_o > 0)

trust_sd <- sd(power_data$Q23_2[power_data$Q23_2 %in% 1:10])
high_use <- mean(power_data$D7[power_data$D7 %in% 1:5] %in% 4:5)

# Power analysis parameters
contrast_sd <- 1.5
alpha <- 0.05
power <- 0.80
h1_effect <- 0.05
h2_effect <- 0.15

z <- qnorm(1 - alpha / 2) + qnorm(power)

h1_n <- ceiling(z^2 * contrast_sd^2 / (trust_sd^2 * h1_effect^2))
h2_n <- ceiling(z^2 * contrast_sd^2 / (high_use * (1 - high_use) * h2_effect^2))

print(data.frame(H1 = h1_n, H2 = h2_n, Required_sample = max(h1_n, h2_n)))
