# Recent college graduate unemployment analysis

# Recent college grad analysis

#############################################################################
# Preliminaries: Loading packages and data
#############################################################################

## Libraries
library(dplyr)
library(survey)
library(srvyr)
library(slider)
library(tidyr)
library(scales)
library(zoo)
library(ipumsr)
library(matrixStats)
library(forcats)
library(ggplot2)


## Load data
### Description: 2009-2023 one-year ACS data. Filters for: DEGFIELD not NA, EDUC: not in school, Age: 22-27.
ddi <- read_ipums_ddi("usa_00039.xml")
recent_grad_data <- read_ipums_micro(ddi)

### Degree codes with STEM/non-STEM, big, and detailed categories
Degree_codes <- read_xlsx("Degree_fields_codes_groups.xlsx")

### 2 digit degree codes for ACS
two_digit_degrees <- read_xlsx("two_digit_majors.xlsx")

#############################################################################
# Part 1: Summary statistics using annual ACS data
#############################################################################

# Note for this section: EMPSTAT: 1 = Employed, 2 = Unemployed, 3 = NILF, 0 = N/A

## Unemployment rate for broad degree categories (2 digit DEGFIELD)

Unemployment_broad <- recent_grad_data %>%
  group_by(DEGFIELD, YEAR, EMPSTAT) %>%
  summarise(total = sum(PERWT)) %>%
  pivot_wider(names_from = EMPSTAT, values_from = total) %>%
  mutate(Unemployment_rate = `2`/(`1`+`2`)) %>%
  select(DEGFIELD, YEAR, Unemployment_rate) %>%
  pivot_wider(names_from = YEAR, values_from = Unemployment_rate) %>%
  left_join(two_digit_degrees, by = c("DEGFIELD" = "Code"))

## Unemployment rate for detailed degree categories (4 digit DEGFIELDD)

Unemployment_detailed <- recent_grad_data %>%
  group_by(DEGFIELDD, YEAR, EMPSTAT) %>%
  summarise(total = sum(PERWT)) %>%
  pivot_wider(names_from = EMPSTAT, values_from = total) %>%
  mutate(Unemployment_rate = `2`/(`1`+`2`)) %>%
  select(DEGFIELDD, YEAR, Unemployment_rate) %>%
  pivot_wider(names_from = YEAR, values_from = Unemployment_rate) %>%
  left_join(Degree_codes, by = c("DEGFIELDD" = "Degree_code"))

# Employment to population ratio for STEM/Non-STEM

EPOP_STEM <- recent_grad_data %>%
  left_join(Degree_codes, by = c("DEGFIELDD" = "Degree_code")) %>%
  group_by(Degree_group_big, YEAR, EMPSTAT) %>%
  summarise(total = sum(PERWT)) %>%
  pivot_wider(names_from = EMPSTAT, values_from = total) %>%
  mutate(Employment_rate = `1`/(`1`+`2`+`3`)) %>%
  select(Degree_group_big, YEAR, Employment_rate) %>%
  pivot_wider(names_from = YEAR, values_from = Employment_rate)

## Employment to population ratio for broad degree categories (2 digit DEGFIELD)

EPOP_broad <- recent_grad_data %>%
  group_by(DEGFIELD, YEAR, EMPSTAT) %>%
  summarise(total = sum(PERWT)) %>%
  pivot_wider(names_from = EMPSTAT, values_from = total) %>%
  mutate(Employment_rate = `1`/(`1`+`2`+`3`)) %>%
  select(DEGFIELD, YEAR, Employment_rate) %>%
  pivot_wider(names_from = YEAR, values_from = Employment_rate) %>%
  left_join(two_digit_degrees, by = c("DEGFIELD" = "Code"))

## Employment to population ratio for detailed degree categories (4 digit DEGFIELDD)

EPOP_detailed <- recent_grad_data  %>%
  group_by(DEGFIELDD, YEAR, EMPSTAT) %>%
  summarise(total = sum(PERWT)) %>%
  pivot_wider(names_from = EMPSTAT, values_from = total) %>%
  mutate(Employment_rate = `1`/(`1`+`2`+`3`)) %>%
  select(DEGFIELDD, YEAR, Employment_rate) %>%
  pivot_wider(names_from = YEAR, values_from = Employment_rate) %>%
  left_join(Degree_codes, by = c("DEGFIELDD" = "Degree_code"))

## NILF for broad degree categories (2 digit DEGFIELD)

NILF_broad <- recent_grad_data %>%
  group_by(DEGFIELD, YEAR, EMPSTAT) %>%
  summarise(total = sum(PERWT)) %>%
  pivot_wider(names_from = EMPSTAT, values_from = total) %>%
  mutate(NILF_rate = `3`/(`1`+`2`+`3`)) %>%
  select(DEGFIELD, YEAR, NILF_rate) %>%
  pivot_wider(names_from = YEAR, values_from = NILF_rate) %>%
  left_join(two_digit_degrees, by = c("DEGFIELD" = "Code"))

## NILF for detailed degree categories (4 digit DEGFIELD)

NILF_detailed <- recent_grad_data  %>%
  group_by(DEGFIELDD, YEAR, EMPSTAT) %>%
  summarise(total = sum(PERWT)) %>%
  pivot_wider(names_from = EMPSTAT, values_from = total) %>%
  mutate(NILF_rate = `3`/(`1`+`2`+`3`)) %>%
  select(DEGFIELDD, YEAR, NILF_rate) %>%
  pivot_wider(names_from = YEAR, values_from = NILF_rate) %>%
  left_join(Degree_codes, by = c("DEGFIELDD" = "Degree_code"))

## Earnings data for broad degree categories (2 digit DEGFIELD)

Earnings_broad <- recent_grad_data %>%
  filter(INCWAGE != 999998 & INCWAGE != 999999, EMPSTAT == 1) %>%
  group_by(YEAR, DEGFIELD) %>%
  summarise(weighted_median_salary = weightedMedian(INCWAGE, w = PERWT, na.rm = TRUE)) %>%
  pivot_wider(names_from = YEAR, values_from = weighted_median_salary) %>%
  left_join(two_digit_degrees, by = c("DEGFIELD" = "Code"))

## Earnings data for detailed degree categories (4 digit DEGFIELDD)

Earnings_detailed <- recent_grad_data %>%
  filter(INCWAGE != 999998 & INCWAGE != 999999, EMPSTAT == 1) %>%
  group_by(YEAR, DEGFIELDD) %>%
  summarise(weighted_median_salary = weightedMedian(INCWAGE, w = PERWT, na.rm = TRUE)) %>%
  pivot_wider(names_from = YEAR, values_from = weighted_median_salary) %>%
  left_join(Degree_codes, by = c("DEGFIELDD" = "Degree_code"))



###########################################################################################
# Part 2: Creating confidence intervals from annual ACS data using replicate weights 
###########################################################################################

# Preliminaries
## Designate replicate weights to get standard errors for this section 
rep_vars <- grep("^REPWTP[0-9]+$", names(recent_grad_data), value = TRUE)


## Unemployment rate for broad degree categories (2 digit DEGFIELD)

Unemployment_broad_est <- recent_grad_data %>%
  filter(EMPSTAT == 1 | EMPSTAT == 2) %>%
  mutate(Unemployed = ifelse(EMPSTAT ==2, 1,0)) %>%
  select(YEAR, Unemployed, PERWT, DEGFIELD, all_of(rep_vars)) %>%
  mutate(
    YEAR       = as.integer(YEAR),
    Unemployed = as.numeric(Unemployed),                 # 1 = unemployed
    DEGFIELD  = haven::as_factor(DEGFIELD),            # labelled factor
    DEGFIELD  = fct_drop(DEGFIELD, c("NIU", "Missing", "N/A"))
  )

acs_rep <- svrepdesign(
  data             = Unemployment_broad_est,
  weights          = ~PERWT,
  repweights       = Unemployment_broad_est[rep_vars],
  type             = "successive-difference",
  combined.weights = TRUE,
  mse              = TRUE
)

acs_srv <- as_survey_rep(acs_rep)

nonempty <- acs_srv %>%
  mutate(in_lf = !is.na(Unemployed)) %>%          # or your own LF flag
  group_by(YEAR, DEGFIELD) %>%
  summarise(lf_total = survey_total(in_lf), .groups = "drop") %>%
  filter(lf_total > 0)  

Unemployment_broad_est <- acs_srv %>%
  semi_join(nonempty, by = c("YEAR", "DEGFIELD")) %>%  # drop empty cells
  group_by(YEAR, DEGFIELD) %>%
  summarise(
    unemp = survey_mean(Unemployed,
                        vartype = "ci",
                        level   = 0.95,
                        na.rm   = TRUE),    # <- Fix 2 (harmless here)
    .groups = "drop"
  )


## Unemployment rate for detailed degree categories (4 digit DEGFIELDD)

Unemployment_detailed_est <- recent_grad_data %>%
  filter(EMPSTAT == 1 | EMPSTAT == 2) %>%
  mutate(Unemployed = ifelse(EMPSTAT ==2, 1,0)) %>%
  select(YEAR, Unemployed, PERWT, DEGFIELDD, all_of(rep_vars)) %>%
  mutate(
    YEAR       = as.integer(YEAR),
    Unemployed = as.numeric(Unemployed),                 # 1 = unemployed
    DEGFIELDD  = haven::as_factor(DEGFIELDD),            # labelled factor
    DEGFIELDD  = fct_drop(DEGFIELDD, c("NIU", "Missing", "N/A"))
  )

acs_rep <- svrepdesign(
  data             = Unemployment_detailed_est,
  weights          = ~PERWT,
  repweights       = Unemployment_detailed_est[rep_vars],
  type             = "successive-difference",
  combined.weights = TRUE,
  mse              = TRUE
)

acs_srv <- as_survey_rep(acs_rep)

nonempty <- acs_srv %>%
  mutate(in_lf = !is.na(Unemployed)) %>%          # or your own LF flag
  group_by(YEAR, DEGFIELDD) %>%
  summarise(lf_total = survey_total(in_lf), .groups = "drop") %>%
  filter(lf_total > 0)  

Unemployment_detailed_est <- acs_srv %>%
  semi_join(nonempty, by = c("YEAR", "DEGFIELDD")) %>%  # drop empty cells
  group_by(YEAR, DEGFIELDD) %>%
  summarise(
    unemp = survey_mean(Unemployed,
                        vartype = "ci",
                        level   = 0.95,
                        na.rm   = TRUE),    # <- Fix 2 (harmless here)
    .groups = "drop"
  )

# EPOP for all young graduates

EPOP_total_est <- recent_grad_data %>%
  filter(EMPSTAT == 1 | EMPSTAT == 2 | EMPSTAT ==3) %>%
  mutate(Employed = ifelse(EMPSTAT ==1, 1,0)) %>%
  select(YEAR, Employed, PERWT, all_of(rep_vars)) %>%
  mutate(
    YEAR       = as.integer(YEAR),
    Employed = as.numeric(Employed)
  )

acs_rep <- svrepdesign(
  data             = EPOP_total_est,
  weights          = ~PERWT,
  repweights       = EPOP_total_est[rep_vars],
  type             = "successive-difference",
  combined.weights = TRUE,
  mse              = TRUE
)

acs_srv <- as_survey_rep(acs_rep)

nonempty <- acs_srv %>%
  mutate(total = !is.na(Employed)) %>%          # or your own LF flag
  group_by(YEAR) %>%
  summarise(total = survey_total(total), .groups = "drop") %>%
  filter(total > 0)  

EPOP_total_est <- acs_srv %>%
  semi_join(nonempty, by = c("YEAR")) %>%  # drop empty cells
  group_by(YEAR) %>%
  summarise(
    emp = survey_mean(Employed,
                      vartype = "ci",
                      level   = 0.95,
                      na.rm   = TRUE),    # <- Fix 2 (harmless here)
    .groups = "drop"
  )


## Employment to population ratio for broad degree categories (2 digit DEGFIELD)

EPOP_broad_est <- recent_grad_data %>%
  filter(EMPSTAT == 1 | EMPSTAT == 2 | EMPSTAT ==3) %>%
  mutate(Employed = ifelse(EMPSTAT ==1, 1,0)) %>%
  select(YEAR, Employed, PERWT, DEGFIELD, all_of(rep_vars)) %>%
  mutate(
    YEAR       = as.integer(YEAR),
    Employed = as.numeric(Employed),                 # 1 = unemployed
    DEGFIELD  = haven::as_factor(DEGFIELD),            # labelled factor
    DEGFIELD  = fct_drop(DEGFIELD, c("NIU", "Missing", "N/A"))
  )

acs_rep <- svrepdesign(
  data             = EPOP_broad_est,
  weights          = ~PERWT,
  repweights       = EPOP_broad_est[rep_vars],
  type             = "successive-difference",
  combined.weights = TRUE,
  mse              = TRUE
)

acs_srv <- as_survey_rep(acs_rep)

nonempty <- acs_srv %>%
  mutate(total = !is.na(Employed)) %>%          # or your own LF flag
  group_by(YEAR, DEGFIELD) %>%
  summarise(total = survey_total(total), .groups = "drop") %>%
  filter(total > 0)  

EPOP_broad_est <- acs_srv %>%
  semi_join(nonempty, by = c("YEAR", "DEGFIELD")) %>%  # drop empty cells
  group_by(YEAR, DEGFIELD) %>%
  summarise(
    emp = survey_mean(Employed,
                      vartype = "ci",
                      level   = 0.95,
                      na.rm   = TRUE),    # <- Fix 2 (harmless here)
    .groups = "drop"
  )

## Employment to population ratio for detailed degree categories (4 digit DEGFIELDD)

EPOP_detailed_est <- recent_grad_data %>%
  filter(EMPSTAT == 1 | EMPSTAT == 2 | EMPSTAT ==3) %>%
  mutate(Employed = ifelse(EMPSTAT ==1, 1,0)) %>%
  select(YEAR, Employed, PERWT, DEGFIELDD, all_of(rep_vars)) %>%
  mutate(
    YEAR       = as.integer(YEAR),
    Employed = as.numeric(Employed),                 # 1 = unemployed
    DEGFIELDD  = haven::as_factor(DEGFIELDD),            # labelled factor
    DEGFIELDD  = fct_drop(DEGFIELDD, c("NIU", "Missing", "N/A"))
  )

acs_rep <- svrepdesign(
  data             = EPOP_detailed_est,
  weights          = ~PERWT,
  repweights       = EPOP_detailed_est[rep_vars],
  type             = "successive-difference",
  combined.weights = TRUE,
  mse              = TRUE
)

acs_srv <- as_survey_rep(acs_rep)

nonempty <- acs_srv %>%
  mutate(total = !is.na(Employed)) %>%          # or your own LF flag
  group_by(YEAR, DEGFIELDD) %>%
  summarise(total = survey_total(total), .groups = "drop") %>%
  filter(total > 0)  

EPOP_detailed_est <- acs_srv %>%
  semi_join(nonempty, by = c("YEAR", "DEGFIELDD")) %>%  # drop empty cells
  group_by(YEAR, DEGFIELDD) %>%
  summarise(
    emp = survey_mean(Employed,
                      vartype = "ci",
                      level   = 0.95,
                      na.rm   = TRUE),    # <- Fix 2 (harmless here)
    .groups = "drop"
  )


###########################################################################################
# Part 3: Analysis using the above data
###########################################################################################

# Confidence intervals for top unemployment occupations on the Fed chart

Unemployment_detailed_est %>%
  filter(YEAR == 2023,
         DEGFIELDD %in% c("Anthropology and Archeology", 
                          "Physics", 
                          "Computer Engineering", 
                          "Commercial Art and Graphic Design",
                          "Fine Arts",
                          "Sociology",
                          "Computer Science",
                          "Chemistry", 
                          "Public Policy",
                          "Liberal Arts")) %>%
  ggplot(aes(y = reorder(DEGFIELDD, unemp),                   # keep original ordering
             x = unemp)) +                    # mean on the x-axis
  geom_errorbarh(aes(xmin = unemp_low,      # 95 % CI in grey
                     xmax = unemp_upp),
                 height = 0,                # no whisker caps
                 colour = "grey60",
                 linewidth = 1.2) +
  geom_point(aes(x = unemp_low),  colour = "grey60", size = 2.2) +
  geom_point(aes(x = unemp_upp),  colour = "grey60", size = 2.2) +
  geom_point(colour = "steelblue",          # highlight the mean
             size = 3.5) +
  scale_x_continuous(labels = percent_format(accuracy = 0.1)) +
  labs(x = "Unemployment rate (95 % CI)", y = NULL, title = "Unemployment rates by major have very wide confidence intervals") +
  theme_minimal(base_size = 12) +
  theme(panel.grid.major.y = element_blank())

# Data for top 10 unemployment majors and CIs in Fed chart

Unemployment_standard_errors <- Unemployment_detailed_est %>%
  filter(YEAR == 2023,
         DEGFIELDD %in% c("Anthropology and Archeology", 
                          "Physics", 
                          "Computer Engineering", 
                          "Commercial Art and Graphic Design",
                          "Fine Arts",
                          "Sociology",
                          "Computer Science",
                          "Chemistry", 
                          "Public Policy",
                          "Liberal Arts"))

# Computer and Information Sciences unemployment rate over time

Unemployment_broad_est %>%
  filter(DEGFIELD == "Computer and Information Sciences") %>%
  ggplot(aes(x = YEAR, y = unemp)) +
  geom_errorbar(aes(ymin = unemp_low, ymax = unemp_upp),
                width = 0, colour = "grey60", linewidth = 1.1) +
  # dots at CI ends
  geom_point(aes(y = unemp_low), colour = "grey60", size = 2.2) +
  geom_point(aes(y = unemp_upp), colour = "grey60", size = 2.2) +
  # mean line + dot
  geom_line(colour = "steelblue", linewidth = 1) +
  geom_point(colour = "steelblue", size = 3) +
  scale_y_continuous(labels = percent_format(accuracy = 0.1)) +
  scale_x_continuous(breaks = seq(min(Unemployment_broad_est$YEAR), max(Unemployment_broad_est$YEAR), 1)) +
  labs(title = "Computer and Information Sciences majors' unemployment, Age 22-27",
       x = NULL, y = "Unemployment rate (95% CI)") +
  theme_minimal(base_size = 12)

# Computer and Information Sciences EPOP rate over time

EPOP_broad_est %>%
  filter(DEGFIELD == "Computer and Information Sciences") %>%
  ggplot(aes(x = YEAR, y = emp)) +
  geom_errorbar(aes(ymin = emp_low, ymax = emp_upp),
                width = 0, colour = "grey60", linewidth = 1.1) +
  # dots at CI ends
  geom_point(aes(y = emp_low), colour = "grey60", size = 2.2) +
  geom_point(aes(y = emp_upp), colour = "grey60", size = 2.2) +
  # mean line + dot
  geom_line(colour = "steelblue", linewidth = 1) +
  geom_point(colour = "steelblue", size = 3) +
  scale_y_continuous(labels = percent_format(accuracy = 0.1)) +
  scale_x_continuous(breaks = seq(min(EPOP_broad_est$YEAR), max(EPOP_broad_est$YEAR), 1)) +
  labs(title = "Computer and Information Sciences majors' EPOP, Age 22-27",
       x = NULL, y = "Employment rate (95% CI)") +
  theme_minimal(base_size = 12)

# Unemployment for Computer and Information Sciences majors, plus confidence intevals

Unemployment_computer_info <- Unemployment_broad_est %>%
  filter(DEGFIELD == "Computer and Information Sciences")

# EPOP for Computer and Information Sciences majors, plus confidence intevals

cs_i_epop <- EPOP_broad_est %>%
  filter(DEGFIELD == "Computer and Information Sciences")


###########################################################################################
# Part 4: Follow-on analysis of CPS monthly employment for Computer and Info workers age 22-27
###########################################################################################

# Load CPS sample: CPS monthly and ASEC 2010 through July 2025. Pull employment, EDUC, occupation, school attendance, age. Limit to 22-27. 

ddi <- read_ipums_ddi("cps_00020.xml")
recent_grads_cps_full <- read_ipums_micro(ddi)

recent_grads_cps <- recent_grads_cps_full %>%
  filter(EDUC > 110, # BA or higher
         EMPSTAT >9 & EMPSTAT <20) # Employed only


# CS/Info grads (OCC filter) and All grads time series

total_cs_info_grads_by_month <- recent_grads_cps %>%
  filter(OCC > 999 & OCC < 1200) %>%     # your CS/Info definition
  group_by(YEAR, MONTH) %>%
  summarise(total = sum(WTFINL, na.rm = TRUE), .groups = "drop")


total_monthly_grads <- recent_grads_cps %>%
  group_by(YEAR, MONTH) %>%
  summarise(total = sum(WTFINL, na.rm = TRUE), .groups = "drop")



# Create 12 month moving average of data, which is very noisy

make_ma12_index <- function(df, series_name, base_year = 2019, base_month = 1) {
  out <- df %>%
    transmute(
      date   = as.Date(sprintf("%04d-%02d-01", YEAR, MONTH)),
      series = series_name,
      value  = total
    ) %>%
    arrange(date) %>%
    mutate(
      ma12 = slide_dbl(value, mean, .before = 11, .complete = TRUE)  # MA of values
    )
  
  base_date <- as.Date(sprintf("%04d-%02d-01", base_year, base_month))
  base_ma   <- out$ma12[out$date == base_date]
  
  # Fallback: if Jan 2019 MA is NA, use the first non-NA MA on/after that date
  if (length(base_ma) == 0 || is.na(base_ma) || base_ma == 0) {
    idx <- which(!is.na(out$ma12) & out$date >= base_date)
    base_ma <- if (length(idx)) out$ma12[min(idx)] else NA_real_
  }
  
  out %>% mutate(index_ma12 = 100 * ma12 / base_ma)
}

# Build both series
all_idx <- make_ma12_index(total_monthly_grads,        "All 22-27 BA+ workers")
cs_idx  <- make_ma12_index(total_cs_info_grads_by_month, "22-27 BA+ workers, Computer occupations")

# Combine series
plot_df <- bind_rows(all_idx, cs_idx)

# Plot (drops months before the first defined 12-mo MA)
ggplot(filter(plot_df, !is.na(index_ma12)),
       aes(x = date, y = index_ma12, colour = series)) +
  geom_line(linewidth = 1) +
  labs(title = "Young graduate employment, 12 month moving average (Jan 2019 = 100)",
       x = NULL, y = "Index (12-mo MA)", colour = NULL) +
  scale_y_continuous(labels = label_number(accuracy = 1)) +
  scale_x_date(date_breaks = "12 months", date_labels = "%Y") +
  theme_minimal(base_size = 12) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

recent_grads_monthly_index <- plot_df %>%
  filter(!is.na(index_ma12)) %>%
  group_by(date, series) %>%
  summarise(ma12 = sum(index_ma12)) %>%
  pivot_wider(names_from = series, values_from = ma12) %>%
  rename(`All occupations` = `All 22-27 BA+ workers`,
         `Computer occupations` = `22-27 BA+ workers, Computer occupations`)
# Export
write.csv(recent_grads_monthly_index, "recent_grads_monthly_emp_index.csv")

