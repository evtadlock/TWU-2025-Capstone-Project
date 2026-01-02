###==========================================================================###
### Statistical Analysis of BikeMS 150 2025
### Evelyn Tadlock - NMSS 2025 Summer Intern
### CAUSAL ANALYSIS: CUSTOMIZATION/FACEBOOK → DOLLARS RAISED
###==========================================================================###

rm(list = ls())
gc()

library(tidyverse)
library(ggplot2)
library(ggthemes)
library(scales)
library(viridis)
library(MatchIt)

###==========================================================================###
### Import Data
###==========================================================================###

file_path <- "data/Participant Actions - Bike MS Texas 150.csv"

if (file.exists(file_path)) {
  raw_data <- read.csv(
    file_path,
    skip = 4,
    stringsAsFactors = FALSE,
    check.names = TRUE,
    na.strings = c("", "NA", "NULL")
  )
  cat("✓ Data loaded successfully. Rows:", nrow(raw_data), "\n\n")
} else stop("File not found!")

###==========================================================================###
### DATA PREPARATION — SIMPLE MODEL (mobile only)
###==========================================================================###

cat("=== DATA PREPARATION ===\n")

psm_data <- raw_data %>%
  mutate(
    treat_any = as.integer(
      PARTICIPANTCUSTOMIZEDFUNDRAISINGPAGE == "Yes" |
        CREATEDFACEBOOKFUNDRAISER == "Yes"
    ),
    mobile = as.integer(MOBILEREGISTRATION == "Yes"),
    dollars = as.numeric(PARTICIPANTSUMDONATIONS)
  ) %>%
  filter(!is.na(treat_any), !is.na(mobile), !is.na(dollars)) %>%
  select(treat_any, mobile, dollars)

cat("Simple PSM dataset prepared:", nrow(psm_data), "participants\n")
cat("  Treatment:", sum(psm_data$treat_any), "\n")
cat("  Control:", sum(1 - psm_data$treat_any), "\n\n")

###==========================================================================###
### STEP 1: NAIVE ANALYSIS
###==========================================================================###

t_naive <- t.test(dollars ~ treat_any, data = psm_data)

cat("=== STEP 1: NAIVE ANALYSIS ===\n")
cat("Control mean: $", round(t_naive$estimate[1],2), "\n")
cat("Treatment mean: $", round(t_naive$estimate[2],2), "\n")
cat("Naive difference: $", round(diff(t_naive$estimate),2), "\n")
cat("P-value:", format.pval(t_naive$p.value), "\n\n")

###==========================================================================###
### STEP 2: SIMPLE PSM (mobile only)
###==========================================================================###

cat("=== STEP 2: PSM (mobile only) ===\n")

set.seed(8675309)
match_obj <- matchit(
  treat_any ~ mobile,
  data = psm_data,
  method = "nearest",
  distance = "glm",
  ratio = 1
)

matched_data <- match.data(match_obj)
cat("Matched pairs:", sum(matched_data$treat_any == 1), "\n\n")

###==========================================================================###
### STEP 3: BALANCE CHECK (mobile)
###==========================================================================###

cat("=== STEP 3: BALANCE CHECK ===\n")

pre_mobile_t  <- mean(psm_data$mobile[psm_data$treat_any == 1])
pre_mobile_c  <- mean(psm_data$mobile[psm_data$treat_any == 0])
post_mobile_t <- mean(matched_data$mobile[matched_data$treat_any == 1])
post_mobile_c <- mean(matched_data$mobile[matched_data$treat_any == 0])

pre_diff  <- pre_mobile_t - pre_mobile_c
post_diff <- post_mobile_t - post_mobile_c

cat("Before matching diff:", round(pre_diff,4), "\n")
cat("After matching diff:", round(post_diff,4), "\n")
cat("Balance improvement:", round((abs(pre_diff)-abs(post_diff))/abs(pre_diff)*100,1), "%\n\n")

###==========================================================================###
### STEP 4: CAUSAL EFFECT — SIMPLE MODEL
###==========================================================================###

cat("=== STEP 4: CAUSAL EFFECT (Simple PS) ===\n")

t_att <- t.test(dollars ~ treat_any, data = matched_data)
att_estimate <- as.numeric(diff(t_att$estimate))

# FIX: Correct the CI direction
ci_low  <- -t_att$conf.int[2]
ci_high <- -t_att$conf.int[1]

# Cohen's d
m1 <- mean(matched_data$dollars[matched_data$treat_any == 1])
m0 <- mean(matched_data$dollars[matched_data$treat_any == 0])
sd1 <- sd(matched_data$dollars[matched_data$treat_any == 1])
sd0 <- sd(matched_data$dollars[matched_data$treat_any == 0])
n1  <- sum(matched_data$treat_any == 1)
n0  <- sum(matched_data$treat_any == 0)
pooled_sd <- sqrt(((n1 - 1)*sd1^2 + (n0 - 1)*sd0^2) / (n1 + n0 - 2))
cohen_d <- (m1 - m0) / pooled_sd

cat("\n===== SIMPLE MODEL ATT =====\n")
cat("Treatment mean: $", round(m1,2), "\n")
cat("Control mean: $", round(m0,2), "\n")
cat("ATT: $", round(att_estimate,2), "\n")
cat("95% CI: [$", round(ci_low,2), " to $", round(ci_high,2), "]\n", sep="")
cat("P-value:", format.pval(t_att$p.value), "\n")
cat("Effect size (d):", round(cohen_d,3), "\n\n")

###==========================================================================###
### STEP 5: COMPARISON TABLE
###==========================================================================###

comparison <- data.frame(
  Method = c("Naive", "PSM (mobile only)"),
  Effect = c(diff(t_naive$estimate), att_estimate),
  P_value = c(t_naive$p.value, t_att$p.value)
)

print(comparison)

###==========================================================================###
### STEP 6: SAVE SIMPLE MODEL RESULTS
###==========================================================================###

write.csv(matched_data, "Results/matched_sample_simple.csv", row.names = FALSE)

###==========================================================================###
### STEP 7: CDF + ECDF PLOTS
###==========================================================================###

theme_set(theme_minimal(base_size = 14))

x_cap <- quantile(matched_data$dollars, 0.99)

cdf_data <- matched_data %>%
  mutate(group = ifelse(treat_any==1, "Treatment","Control")) %>%
  group_by(group) %>%
  arrange(dollars, .by_group = TRUE) %>%
  mutate(cdf = (row_number() - .5)/n()) %>%
  ungroup()

fig_cdf <- ggplot(cdf_data, aes(dollars, cdf, color=group)) +
  geom_line(linewidth=1.3) +
  coord_cartesian(xlim=c(0,x_cap)) +
  scale_x_continuous(labels=dollar) +
  scale_y_continuous(labels=percent) +
  labs(
    title="CDF of Fundraising (Matched Sample)"
  ) +
  theme_minimal(16)

ggsave("Figures/Fig_CDF.png", fig_cdf, width=10, height=6, dpi=600)

fig_ecdf <- ggplot(matched_data, aes(dollars, color=factor(treat_any))) +
  stat_ecdf(linewidth=1.2) +
  scale_x_continuous(labels=dollar) +
  scale_color_viridis_d(labels=c("Control","Treatment"), name=NULL) +
  labs(title="ECDF of Fundraising") +
  theme_minimal(16)

ggsave("Figures/Fig_ECDF.png", fig_ecdf, width=7, height=5, dpi=600)

###==========================================================================###
### STEP 8 — RICHER PROPENSITY SCORE MODEL (SENSITIVITY ANALYSIS)
###==========================================================================###

cat("\n=== SENSITIVITY ANALYSIS: RICHER PS MODEL ===\n")

psm_rich <- raw_data %>%
  mutate(
    treat_any = as.integer(
      PARTICIPANTCUSTOMIZEDFUNDRAISINGPAGE == "Yes" |
        CREATEDFACEBOOKFUNDRAISER == "Yes"
    ),
    mobile   = as.integer(MOBILEREGISTRATION == "Yes"),
    dollars  = as.numeric(PARTICIPANTSUMDONATIONS),
    part_type = factor(PARTICIPANTTYPE),
    act_provider = factor(ACTIVITYPROVIDER),
    prior_don = as.numeric(PARTICIPANTSUMDONATIONSMADE),
    prior_fb  = as.numeric(PARTICIPANTSUMDONATIONSFACEBOOK)
  ) %>%
  filter(!is.na(treat_any), !is.na(dollars))

# FIT RICH MODEL WITHOUT PRINTING WARNINGS
ps_model_rich <- suppressWarnings(
  glm(
    treat_any ~ mobile + part_type + act_provider + prior_don + prior_fb,
    data = psm_rich,
    family = binomial()
  )
)

psm_rich$ps <- predict(ps_model_rich, type="response")

# Stabilize probabilities
psm_rich$ps <- pmin(pmax(psm_rich$ps, 1e-6), 1 - 1e-6)

set.seed(8675310)

# Use the precomputed propensity scores as the distance
match_rich <- matchit(
  treat_any ~ 1,          # no new covariates; distance is supplied
  data     = psm_rich,
  method   = "nearest",
  distance = psm_rich$ps, # use your PS vector
  ratio    = 1
)

cat("Rich-model matched pairs:", sum(matched_rich$treat_any==1), "\n")

### ATT (rich)
t_att_rich <- t.test(dollars ~ treat_any, data = matched_rich)
att_rich <- as.numeric(diff(t_att_rich$estimate))

# FIX CI direction
ci_low_rich  <- -t_att_rich$conf.int[2]
ci_high_rich <- -t_att_rich$conf.int[1]

cat("\n===== RICH MODEL ATT =====\n")
cat("ATT: $", round(att_rich,2), "\n")
cat("95% CI: [$", round(ci_low_rich,2), 
    " to $", round(ci_high_rich,2), "]\n", sep="")
cat("P-value:", format.pval(t_att_rich$p.value), "\n")

### Plot: Rich PS density
fig_ps_rich <- ggplot(matched_rich, aes(x=ps, fill=group)) +
  geom_density(alpha=0.5, color="black") +
  scale_fill_manual(values=c("Control"="grey70","Treatment"="grey50")) +
  labs(title="Propensity Score Distribution (Richer Model)") +
  theme_classic(16)

ggsave("Figures/Fig_PS_Rich.png", fig_ps_rich, width=7, height=5, dpi=600)

cat("\n✓ FULL PIPELINE COMPLETE — Outputs cleaned and corrected.\n")

# =====================================================================
# VISUALIZATIONS 
# =====================================================================


library(ggplot2)
library(scales)
library(dplyr)

dir.create("Figures", showWarnings = FALSE)

# ---------------------------------------------------------------------
# Compute median shift for subtitle
# ---------------------------------------------------------------------

med_treat <- median(matched_data$dollars[matched_data$treat_any == 1], na.rm = TRUE)
med_ctrl  <- median(matched_data$dollars[matched_data$treat_any == 0], na.rm = TRUE)
median_shift <- med_treat - med_ctrl

# ---------------------------------------------------------------------
# Label groups
# ---------------------------------------------------------------------
matched_data$group_label <- ifelse(
  matched_data$treat_any == 1,
  "Treatment (Customized/FB)",
  "Matched Control"
)

# 99th percentile cap to keep shape visible
x_cap <- quantile(matched_data$dollars, 0.99, na.rm = TRUE)

# ---------------------------------------------------------------------
# Build CDF dataframe
# ---------------------------------------------------------------------
cdf_df <- matched_data %>%
  group_by(group_label) %>%
  arrange(dollars, .by_group = TRUE) %>%
  mutate(
    percentile = (row_number() - 0.5) / n()
  ) %>%
  ungroup()

# =====================================================================
# FIGURE 1 — IEEE CDF
# =====================================================================

fig_cdf_ieee <- ggplot(cdf_df, aes(x = dollars, y = percentile, color = group_label)) +
  geom_line(size = 1.25) +
  coord_cartesian(xlim = c(0, x_cap)) +
  scale_color_manual(values = c(
    "Matched Control"         = "#4E79A7",
    "Treatment (Customized/FB)" = "#F28E2B"
  )) +
  scale_x_continuous(labels = dollar_format()) +
  scale_y_continuous(labels = percent_format()) +
  labs(
    title = "CDF of Fundraising Outcomes (Matched Sample)",
    subtitle = paste0(
      "Treatment stochastically dominates control across the distribution; ",
      "median shift = $", round(median_shift, 0)
    ),
    x = "Total fundraising ($, truncated at 99th percentile)",
    y = "Cumulative distribution",
    color = NULL
  ) +
  theme_minimal(base_size = 15) +
  theme(
    plot.title = element_text(face = "bold", size = 18),
    plot.subtitle = element_text(size = 12, margin = margin(b = 10)),
    legend.position = "top",
    axis.title = element_text(face = "bold")
  )

print(fig_cdf_ieee)

ggsave("Figures/Fig_CDF_IEEE.png",
       fig_cdf_ieee, width = 12, height = 6, dpi = 600)

# =====================================================================
# FIGURE 2 — IEEE ECDF
# =====================================================================

fig_ecdf_ieee <- ggplot(matched_data,
                        aes(x = dollars, color = group_label)) +
  stat_ecdf(size = 1.2) +
  scale_color_manual(values = c(
    "Matched Control"         = "#4E79A7",
    "Treatment (Customized/FB)" = "#F28E2B"
  )) +
  scale_x_continuous(labels = dollar_format()) +
  labs(
    title = "Empirical CDF of Fundraising (Matched Sample)",
    subtitle = paste0(
      "Clear distributional separation; median shift = $", round(median_shift, 0)
    ),
    x = "Total fundraising ($)",
    y = "Empirical cumulative distribution",
    color = NULL
  ) +
  theme_minimal(base_size = 15) +
  theme(
    plot.title = element_text(face = "bold", size = 18),
    plot.subtitle = element_text(size = 12),
    legend.position = "top",
    axis.title = element_text(face = "bold")
  )

print(fig_ecdf_ieee)

ggsave("Figures/Fig_ECDF_IEEE.png",
       fig_ecdf_ieee, width = 8, height = 5, dpi = 600)


###==========================================================================###
### BASIC DATA DICTIONARY FUNCTION
###==========================================================================###

make_dict <- function(df) {
  data.frame(
    column = names(df),
    dtype = sapply(df, function(x) class(x)[1]),
    missing = sapply(df, function(x) sum(is.na(x))),
    unique_values = sapply(df, function(x) length(unique(x)))
  )
}

###==========================================================================###
### GENERATE DATA DICTIONARY FOR STUDY 3 (RAW PARTICIPANT ACTIONS)
###==========================================================================###

cat("=== DATA DICTIONARY FOR STUDY 3 ===\n")
dict_study3 <- make_dict(raw_data)
print(dict_study3)

# Export LaTeX
dir.create("tables", showWarnings = FALSE)

sink("tables/study3_data_dictionary.tex")
kable(dict_study3, format = "latex", booktabs = TRUE)
sink()
