# =============================================================================
# Cardiovascular Disease Risk & Hypertension Management Among U.S. Health
# Center Patients — 2022 Health Center Patient Survey (HCPS)
#
# Author: Marisol Cabrera
# Data:   HRSA 2022 HCPS Public Use File (R version: hcps_puf_2022_2025.rds)
#         https://data.hrsa.gov/topics/health-centers/hcps
#
# Outputs (saved to output/):
#   1. cvd_prevalence_overall.csv      weighted CVD prevalence
#   2. cvd_prevalence_by_subgroup.csv  CVD prevalence by age and insurance
#   3. cvd_adjusted_odds_ratios.csv    survey-weighted logistic regression
#   4. hcps_cvd_forest_plot.png        forest plot of adjusted ORs
#   5. htn_care_cascade.csv            hypertension care cascade estimates
#   6. hcps_htn_cascade.png            care cascade bar chart
#
# Notes:
#   - The PUF has no state identifier: all estimates are national.
#   - There is no stroke-specific item; CVD = "ever diagnosed with a
#     cardiovascular disease" (includes but is not limited to stroke).
#   - Cross-sectional data: results are associations, not causal effects.
# =============================================================================

# ---- 0. Setup ---------------------------------------------------------------
options(repos = c(CRAN = "https://cloud.r-project.org"))
pkgs <- c("dplyr", "tidyr", "stringr", "purrr", "survey", "srvyr", "ggplot2")
new  <- pkgs[!pkgs %in% installed.packages()[, "Package"]]
if (length(new)) install.packages(new)

library(dplyr); library(tidyr); library(stringr); library(purrr)
library(survey); library(srvyr); library(ggplot2)

options(survey.lonely.psu = "adjust")   # strata with a single PSU

data_path <- "data/hcps_puf_2022_2025.rds"
out_dir   <- "output"
dir.create(out_dir, showWarnings = FALSE)

# ---- 1. Load & clean --------------------------------------------------------
hcps <- readRDS(data_path)

# Non-substantive responses -> NA (case-insensitive: "Don't know" / "Don't Know")
hcps <- hcps %>%
  mutate(across(where(is.character),
                ~ if_else(tolower(.x) %in% c("missing", "don't know", "refusal", "refused"),
                          NA_character_, .x)))

# ---- 2. Survey design -------------------------------------------------------
# PSU = health center (GranteeID), strata = Final_strata, weight = analwt
des <- hcps %>%
  as_survey_design(ids = GranteeID, strata = Final_strata,
                   weights = analwt, nest = TRUE)

# ---- 3. CVD prevalence ------------------------------------------------------
cvd_overall <- des %>%
  filter(!is.na(CVD)) %>%
  group_by(CVD) %>%
  summarise(pct = survey_prop(vartype = "ci"), n = unweighted(n()))
write.csv(cvd_overall, file.path(out_dir, "cvd_prevalence_overall.csv"), row.names = FALSE)

cvd_subgroups <- map_dfr(c("agecat5", "InsurStatus"), function(g) {
  des %>%
    filter(!is.na(CVD), !is.na(.data[[g]])) %>%
    group_by(level = .data[[g]], CVD) %>%
    summarise(pct = survey_prop(vartype = "ci"), n = unweighted(n())) %>%
    mutate(subgroup = g, .before = 1)
}) %>%
  filter(CVD == "Yes") %>%
  mutate(flag = if_else(n < 30, "Unstable (n < 30)", ""))
write.csv(cvd_subgroups, file.path(out_dir, "cvd_prevalence_by_subgroup.csv"), row.names = FALSE)

# ---- 4. Adjusted logistic regression (adults) ------------------------------
des_s <- des %>%
  filter(agecat5 != "0-17 Years") %>%
  mutate(cvd01       = as.numeric(CVD == "Yes"),
         agecat5     = relevel(factor(agecat5), ref = "18-44 Years"),
         InsurStatus = relevel(factor(InsurStatus), ref = "Privately Obtained Insurance"),
         CON10       = relevel(factor(CON10), ref = "No"),        # hypertension
         CON12       = relevel(factor(CON12), ref = "No"),        # diabetes
         smkstat     = relevel(factor(smkstat), ref = "Non-Smoker"))
# bmi_ind reference = "Neither Overweight or Obese"; race_simp reference = Hispanic

m <- svyglm(cvd01 ~ agecat5 + InsurStatus + CON10 + CON12 + smkstat + bmi_ind + race_simp,
            design = des_s, family = quasibinomial())
summary(m)

or_df <- data.frame(term = names(coef(m)),
                    exp(cbind(OR = coef(m), confint(m))),
                    p = summary(m)$coefficients[, 4],
                    row.names = NULL) %>%
  rename(lo = X2.5.., hi = X97.5..) %>%
  filter(term != "(Intercept)") %>%
  mutate(
    label = recode(term,
      "agecat545-64 Years" = "Age 45–64", "agecat565-74 Years" = "Age 65–74", "agecat575+" = "Age 75+",
      "CON10Yes" = "Hypertension", "CON12Yes" = "Diabetes",
      "bmi_indObese" = "Obese", "bmi_indOverweight" = "Overweight",
      "smkstatCurrent Smoker" = "Current smoker",
      "InsurStatusMedicaid" = "Medicaid", "InsurStatusMedicare" = "Medicare",
      "InsurStatusNoninsured" = "Uninsured", "InsurStatusPublicly Obtained Insurance" = "Other public",
      "race_simpNon-Hispanic Black" = "Black, non-Hispanic",
      "race_simpNon-Hispanic White" = "White, non-Hispanic",
      "race_simpOther" = "Other race"),
    group = case_when(
      str_detect(term, "agecat")      ~ "Age (vs 18–44)",
      str_detect(term, "CON|bmi|smk") ~ "Health conditions",
      str_detect(term, "Insur")       ~ "Insurance (vs private)",
      str_detect(term, "race")        ~ "Race/ethnicity (vs Hispanic)"),
    sig = if_else(lo > 1 | hi < 1, "Significant (p < .05)", "Not significant"))

write.csv(or_df %>% mutate(across(c(OR, lo, hi), ~ round(.x, 2)), p = signif(p, 3)),
          file.path(out_dir, "cvd_adjusted_odds_ratios.csv"), row.names = FALSE)

# ---- 5. Forest plot ---------------------------------------------------------
p_forest <- ggplot(or_df, aes(x = OR, y = reorder(label, OR), color = sig)) +
  geom_vline(xintercept = 1, linetype = "dashed", color = "grey50") +
  geom_errorbar(aes(xmin = lo, xmax = hi), width = 0.25, orientation = "y") +
  geom_point(size = 3) +
  geom_text(aes(label = sprintf("%.2f", OR)), vjust = -0.9, size = 3.2, show.legend = FALSE) +
  facet_grid(group ~ ., scales = "free_y", space = "free_y", switch = "y") +
  scale_x_log10(breaks = c(0.5, 1, 2, 5, 10, 25, 50)) +
  scale_color_manual(values = c("Significant (p < .05)" = "#1f4e79", "Not significant" = "grey60")) +
  labs(x = "Adjusted odds ratio (log scale, 95% CI)", y = NULL, color = NULL,
       title = "Factors associated with cardiovascular disease",
       subtitle = "U.S. health center adults, 2022 Health Center Patient Survey (weighted)",
       caption = paste0(
         "Survey-weighted logistic regression; all factors adjusted simultaneously.\n",
         "Reference groups: age 18–44, private insurance, no hypertension, no diabetes, ",
         "not overweight/obese, non-smoker, Hispanic.\n",
         "Smoking may be underestimated because patients often quit after diagnosis. ",
         "Source: HRSA HCPS 2022 Public Use File.")) +
  theme_minimal(base_size = 12) +
  theme(strip.placement = "outside",
        strip.text.y.left = element_text(angle = 0, face = "bold", hjust = 1),
        legend.position = "top", plot.title = element_text(face = "bold"),
        plot.caption = element_text(hjust = 0, color = "grey40", size = 9))

ggsave(file.path(out_dir, "hcps_cvd_forest_plot.png"), p_forest,
       width = 9, height = 7.5, dpi = 300, bg = "white")

# ---- 6. Hypertension care cascade ------------------------------------------
# FOLL_CONF2a (currently taking) was asked only of those prescribed (FOLL_CONF2 = Yes)
cascade <- des %>%
  filter(agecat5 != "0-17 Years", CON10 == "Yes") %>%
  mutate(
    prescribed = case_when(FOLL_CONF2 == "Yes" ~ 1, FOLL_CONF2 == "No" ~ 0),
    taking     = case_when(FOLL_CONF2 == "No" ~ 0,
                           FOLL_CONF2 == "Yes" & FOLL_CONF2a == "Yes" ~ 1,
                           FOLL_CONF2 == "Yes" & FOLL_CONF2a == "No"  ~ 0),
    checks_bp  = case_when(FOLL_CONF3 == "Yes" ~ 1, FOLL_CONF3 == "No" ~ 0)) %>%
  summarise(
    `Prescribed BP medication`       = survey_mean(prescribed, na.rm = TRUE, vartype = "ci"),
    `Currently taking BP medication` = survey_mean(taking,     na.rm = TRUE, vartype = "ci"),
    `Regularly checks BP`            = survey_mean(checks_bp,  na.rm = TRUE, vartype = "ci"))

cascade_long <- cascade %>%
  pivot_longer(everything(), names_to = "col", values_to = "val") %>%
  mutate(stat = case_when(grepl("_low$", col) ~ "lo",
                          grepl("_upp$", col) ~ "hi",
                          TRUE ~ "pct"),
         step = sub("_(low|upp)$", "", col)) %>%
  select(-col) %>%
  pivot_wider(names_from = stat, values_from = val) %>%
  mutate(step = factor(step, levels = c("Prescribed BP medication",
                                        "Currently taking BP medication",
                                        "Regularly checks BP")))
write.csv(cascade_long, file.path(out_dir, "htn_care_cascade.csv"), row.names = FALSE)

p_cascade <- ggplot(cascade_long, aes(x = step, y = pct * 100)) +
  geom_col(fill = "#1f4e79", width = 0.6) +
  geom_errorbar(aes(ymin = lo * 100, ymax = hi * 100), width = 0.15, color = "grey30") +
  geom_text(aes(y = pct * 100 - 6, label = sprintf("%.0f%%", pct * 100)),
            color = "white", size = 5, fontface = "bold") +
  scale_y_continuous(limits = c(0, 105), breaks = seq(0, 100, 25),
                     labels = function(x) paste0(x, "%")) +
  labs(x = NULL, y = "% of adults with hypertension",
       title = "Hypertension care cascade among health center patients",
       subtitle = "U.S. health center adults ever told they had hypertension, 2022 HCPS (weighted)",
       caption = paste0("Error bars = 95% CI. 'Regularly checks BP' has ~15% item non-response.\n",
                        "Source: HRSA HCPS 2022 Public Use File.")) +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"),
        panel.grid.major.x = element_blank(),
        plot.caption = element_text(hjust = 0, color = "grey40"))

ggsave(file.path(out_dir, "hcps_htn_cascade.png"), p_cascade,
       width = 8, height = 5.5, dpi = 300, bg = "white")

message("Done. Outputs saved to: ", normalizePath(out_dir))
