
# install.packages(c("tidyverse", "broom", "emmeans", "patchwork"))
library(tidyverse)
library(broom)
library(emmeans)
library(patchwork)

outcome_cols <- c("Behavioural intentions" = "#0F6E8C",
                  "Policy support"         = "#D9822B")


# ---- Figure 1: coefficient plot of both cultural models ------------

# Display labels and grouping for each model term.
# The term names must match the coefficient names in summary() exactly
# (e.g. "gender_fNot Woman" assumes the level is spelled "Not Woman").
term_lookup <- tribble(
  ~term,                                ~label,                                     ~group,
  "transnational_fSocial contact only", "Social contact only",                      "Transnational connections\n(ref. neither)",
  "transnational_fBoth",                "Contact and support",                      "Transnational connections\n(ref. neither)",
  "migration_f1.5 generation",          "1.5 generation",                           "Migration history\n(ref. first generation)",
  "migration_fSecond generation",       "Second generation",                        "Migration history\n(ref. first generation)",
  "migration_fThird generation",        "Third generation",                         "Migration history\n(ref. first generation)",
  "language_fEnglish plus other",       "English plus other language(s)",           "Language profile\n(ref. English only)",
  "language_fEnglish not selected",     "English not selected",                     "Language profile\n(ref. English only)",
  "Zidentity_salience",                 "Cultural identity salience (z)",           "Cultural identity\nand connectedness",
  "culture_connect",                    "Heritage connectedness",                   "Cultural identity\nand connectedness",
  "aus_culture",                        "Australian connectedness",                 "Cultural identity\nand connectedness",
  "religion_fYes",                      "Religious affiliation",                    "Controls",
  "gender_fNot Woman",                  "Not woman (ref. woman)",                   "Controls",
  "age",                                "Age",                                      "Controls",
  "atsi_fYes",                          "Aboriginal and/or Torres Strait Islander", "Controls"
)

coef_df <- bind_rows(
  "Behavioural intentions" = tidy(m_beh_1a, conf.int = TRUE),
  "Policy support"         = tidy(m_pol_1a, conf.int = TRUE),
  .id = "outcome"
) |>
  filter(term != "(Intercept)")

# Warn if any model term has no label (it would be silently left out)
unmatched <- setdiff(unique(coef_df$term), term_lookup$term)
if (length(unmatched) > 0) warning("No label for: ", paste(unmatched, collapse = ", "))

coef_df <- coef_df |>
  inner_join(term_lookup, by = "term") |>
  mutate(label   = factor(label, levels = rev(term_lookup$label)),
         group   = factor(group, levels = unique(term_lookup$group)),
         outcome = factor(outcome, levels = names(outcome_cols)),
         sig     = factor(p.value < .05, levels = c(FALSE, TRUE),
                          labels = c("p ≥ .05", "p < .05")))

# The two outcomes are offset vertically so their intervals don't overlap
nudge <- c("Behavioural intentions" = 0.17, "Policy support" = -0.17)

fig1 <- ggplot(coef_df, aes(x = estimate, y = label, colour = outcome)) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey55")

for (o in names(nudge)) {
  d_o <- filter(coef_df, outcome == o)
  fig1 <- fig1 +
    geom_linerange(data = d_o, aes(xmin = conf.low, xmax = conf.high),
                   linewidth = 0.6, position = position_nudge(y = nudge[[o]])) +
    geom_point(data = d_o, aes(shape = sig), size = 2.4, stroke = 0.9,
               position = position_nudge(y = nudge[[o]]))
}

fig1 <- fig1 +
  facet_grid(group ~ ., scales = "free_y", space = "free_y") +
  scale_colour_manual(values = outcome_cols, name = NULL) +
  scale_shape_manual(values = c("p ≥ .05" = 1, "p < .05" = 16),
                     name = NULL, drop = FALSE) +
  labs(x = "Unstandardised coefficient (B) with 95% CI\n(outcomes in standard deviation units)",
       y = NULL) +
  theme_minimal(base_size = 11) +
  theme(strip.text.y       = element_text(angle = 0, hjust = 0, face = "bold"),
        panel.grid.minor   = element_blank(),
        panel.grid.major.y = element_blank(),
        panel.spacing      = unit(0.6, "lines"),
        legend.position    = "bottom")

fig1

ggsave(here("figure1_coefficients.png"), fig1, width = 8, height = 7, dpi = 300, bg = "white")


# ---- Figure 2: estimated marginal means with Bonferroni brackets ---

fmt_p <- function(p) {
  ifelse(p < .001, "p < .001", paste0("p = ", sub("^0", "", sprintf("%.3f", p))))
}

# Adjusted means for one categorical predictor, holding numeric
# predictors at their mean (as in pairwise_bonf). Brackets mark the
# Bonferroni-adjusted pairwise differences with p < .05.
emm_plot <- function(m, factor_name, title, colour, x_title) {
  mf <- model.frame(m)[-1]
  num_vars <- names(mf)[sapply(mf, is.numeric)]
  at_means <- lapply(mf[num_vars], mean)

  emm <- emmeans(m, specs = factor_name, at = at_means)

  emm_df <- as.data.frame(summary(emm))
  names(emm_df)[1] <- "level"
  lv <- levels(emm_df$level)
  emm_df$x <- match(as.character(emm_df$level), lv)

  # Significant Bonferroni-adjusted comparisons, stacked above the means
  y_top <- max(emm_df$upper.CL)
  step  <- 0.13 * diff(range(c(emm_df$lower.CL, emm_df$upper.CL)))

  brackets <- as.data.frame(summary(pairs(emm, adjust = "bonferroni"))) |>
    filter(p.value < .05) |>
    separate(contrast, into = c("g1", "g2"), sep = " - ") |>
    mutate(across(c(g1, g2), ~ str_remove_all(.x, "^\\(|\\)$")),
           x1    = match(g1, lv),
           x2    = match(g2, lv),
           xmin  = pmin(x1, x2),
           xmax  = pmax(x1, x2)) |>
    arrange(xmax - xmin) |>
    mutate(y     = y_top + step * row_number(),
           label = fmt_p(p.value))

  ggplot(emm_df, aes(x = x, y = emmean)) +
    geom_hline(yintercept = 0, linetype = "dashed", colour = "grey60") +
    geom_errorbar(aes(ymin = lower.CL, ymax = upper.CL),
                  width = 0.12, linewidth = 0.6, colour = colour) +
    geom_point(size = 3, colour = colour) +
    geom_segment(data = brackets, aes(x = xmin, xend = xmax, y = y, yend = y),
                 inherit.aes = FALSE, linewidth = 0.4) +
    geom_segment(data = brackets, aes(x = xmin, xend = xmin, y = y, yend = y - step * 0.25),
                 inherit.aes = FALSE, linewidth = 0.4) +
    geom_segment(data = brackets, aes(x = xmax, xend = xmax, y = y, yend = y - step * 0.25),
                 inherit.aes = FALSE, linewidth = 0.4) +
    geom_text(data = brackets, aes(x = (xmin + xmax) / 2, y = y, label = label),
              inherit.aes = FALSE, vjust = -0.5, size = 3.2) +
    scale_x_continuous(breaks = seq_along(lv), labels = str_wrap(lv, 14),
                       expand = expansion(add = 0.5)) +
    scale_y_continuous(expand = expansion(mult = c(0.05, 0.12))) +
    labs(title = title, x = x_title, y = "Adjusted mean (z-score) with 95% CI") +
    theme_minimal(base_size = 11) +
    theme(panel.grid.minor   = element_blank(),
          panel.grid.major.x = element_blank(),
          plot.title         = element_text(face = "bold", size = 11))
}

fig2a <- emm_plot(m_beh_1a, "transnational_f",
                  title   = "A.",
                  colour  = outcome_cols[["Behavioural intentions"]],
                  x_title = "Transnational connections")

fig2b <- emm_plot(m_pol_1a, "language_f",
                  title   = "B.",
                  colour  = outcome_cols[["Policy support"]],
                  x_title = "Language profile")

fig2 <- fig2a + fig2b

fig2

ggsave(here("figure2_marginal_means.png"), fig2, width = 9, height = 4.5, dpi = 300, bg = "white")



####################### descriptive ##############
#
# Needs `survey` (imported with read_sav, labels kept) for the category
# labels, and `s` (zap_labels(survey)) for the numeric codes.
library(haven)

# Step 1: check the codes behind each variable before trusting the figure
for (v in c("migration_history", "parents", "language_count",
            "ethnicity_count", "indigenous", "abtsi", "religion.b")) {
  cat("\n====", v, "====\n")
  print(attr(survey[[v]], "labels"))
  print(table(survey[[v]], useNA = "ifany"))
}

# Denominator: the full sample, as in the sample characteristics table.
# Missing answers count as "not selected". To use only valid answers
# instead, divide by the number of non-missing values for each variable.
N <- nrow(s)

# Panel A: generational background, with second generation split by the
# `parents` question. Labels come from the SPSS value labels, so check
# they read well and edit them in the plot if needed.
gen_df <- survey |>
  filter(!is.na(migration_history)) |>
  mutate(code       = as.numeric(migration_history),
         generation = as.character(as_factor(migration_history)),
         parents_lb = as.character(as_factor(parents)),
         category   = if_else(code == 3,
                              paste0(generation, "\n(", parents_lb, ")"),
                              generation)) |>
  count(code, category) |>
  mutate(pct = 100 * n / N) |>
  arrange(desc(code), category) |>
  mutate(category = factor(category, levels = rev(category)))

# Panel B: separate yes/no characteristics.
# Definitions (check against the codes printed in step 1):
#   religion.b == 1        -> identifies with a religion or faith
#   language_count > 1     -> speaks more than one language at home/with family
#   ethnicity_count > 1    -> selected more than one ethnic identity
#   indigenous == 1        -> Indigenous to a country or region outside Australia
#   abtsi 1-3              -> Aboriginal and/or Torres Strait Islander
ident_df <- tibble(
  category = c("Identifies with a religion or faith",
               "Speaks more than one language\nat home or with family",
               "Selected multiple ethnic identities",
               "Indigenous to a country or region\noutside Australia",
               "Aboriginal and/or Torres Strait Islander"),
  n = c(sum(s$religion.b == 1,      na.rm = TRUE),
        sum(s$language_count > 1,   na.rm = TRUE),
        sum(s$ethnicity_count > 1,  na.rm = TRUE),
        sum(s$indigenous == 1,      na.rm = TRUE),
        sum(s$abtsi %in% 1:3))
) |>
  mutate(pct = 100 * n / N) |>
  arrange(desc(pct)) |>
  mutate(category = factor(category, levels = rev(category)))

# Step 2: compare these with the sample characteristics table
print(gen_df)
print(ident_df)

desc_bar <- function(df, title, fill) {
  ggplot(df, aes(x = pct, y = category)) +
    geom_col(fill = fill, width = 0.65) +
    geom_text(aes(label = sprintf("%.1f%%", pct)), hjust = -0.15, size = 3.4) +
    scale_x_continuous(limits = c(0, 60), breaks = seq(0, 60, 20),
                       labels = \(x) paste0(x, "%"),
                       expand = expansion(mult = c(0, 0.02))) +
    labs(title = title, x = "Percentage of respondents", y = NULL) +
    theme_minimal(base_size = 11) +
    theme(panel.grid.minor   = element_blank(),
          panel.grid.major.y = element_blank(),
          plot.title         = element_text(face = "bold", size = 11),
          plot.title.position = "plot")
}

fig_desc <- desc_bar(gen_df,   "A.",             "#0F6E8C") /
            desc_bar(ident_df, "B.", "#D9822B")

fig_desc
library(here)

#ggsave(here("figure_sample_characteristics.png"), fig_desc, width = 8, height = 7, dpi = 300, bg = "white")
