# Anderson (2017) replication
# ECO 6713, propensity score design

# Run from the project folder (see README for the folder layout)

# Packages
library(haven)
library(dplyr)
library(fixest)
library(ggplot2)

# Load data
college <- read_dta("anderson_data/college data.dta")
games   <- read_dta("anderson_data/covers_data.dta")
st      <- read.csv("data/stress_tests.csv", stringsAsFactors = FALSE)

# Merge stress-test variables onto college data
college <- left_join(college, st, by = c("teamname", "year"))

# Check the merge worked
stopifnot(nrow(college) == 2807)

# STEP 1: Explore the data

names(games)      # variables in game file
names(college)    # variables in college file

nrow(games)                                 # number of games
nrow(distinct(games, teamname, season))     # number of team-seasons

writeLines(readLines("anderson_data/generate tables.do", n = 250))   # first 250 lines of do-file



# ============================================
# STEP 2a: Clean game data
# Apply the paper's sample restrictions (do-file lines 86-113):
# drop duplicates, number weeks, keep weeks 1-12,
# drop bowl games, keep seasons with 8+ lines
# ============================================

g <- games %>%
  filter(!(team %in% c(68, 136) & date == as.Date(14568, origin = "1960-01-01") & is.na(line))) %>%
  arrange(team, season, date) %>%
  group_by(team, season) %>%
  mutate(week = row_number()) %>%
  ungroup() %>%
  filter(week <= 12, !(month %in% c(12, 1))) %>%
  group_by(teamname, season) %>%
  filter(sum(!is.na(line)) >= 8) %>%
  ungroup() %>%
  mutate(win = ifelse(is.na(line), NA, win))

nrow(g)

# ============================================
# STEP 2b: Propensity score
# Logit of win on a 5th-order polynomial of the betting line
# (do-file lines 117-122; paper Section IIIA)
# Target range: 0.005 to 0.994
# ============================================

# Estimate the logit
ps_model <- glm(win ~ line + I(line^2) + I(line^3) + I(line^4) + I(line^5),
                family = binomial, data = g)

# Predicted probability of winning each game = propensity score
g$pscore <- predict(ps_model, newdata = g, type = "response")

# Check the range against the paper
summary(g$pscore)

# Histogram of propensity scores
ggplot(g, aes(x = pscore)) +
  geom_histogram(bins = 50) +
  labs(title = "Propensity score: probability of winning",
       x = "Propensity score", y = "Games")

# Saving clean histogram for ppt

ggsave("pscore_histogram.png", width = 7, height = 4.5, dpi = 300)

# ============================================
# STEP 2b-2: Clean betting line (do-file lines 60-95)
# Remove the part of each line explained by how much the team
# beat or missed the spread in earlier weeks; used for expected wins
# ============================================

g$outperform <- g$realspread + g$line

# How much the team beat the spread in each week (0 if no game/line)
for (i in 1:11) {
  op <- g %>% filter(week == i) %>% select(teamname, season, op = outperform)
  g <- left_join(g, op, by = c("teamname", "season"))
  g$op[is.na(g$op)] <- 0
  names(g)[names(g) == "op"] <- paste0("op", i)
}

# Week 1 line stays as is; weeks 2-12 remove the part explained by earlier weeks
g$line_clean <- ifelse(g$week == 1, g$line, NA)
for (i in 2:12) {
  terms <- paste0("op", 1:(i-1), " + I(op", 1:(i-1), "^2) + I(op", 1:(i-1), "^3)", collapse = " + ")
  rows  <- g$week == i & !is.na(g$line)
  m     <- lm(as.formula(paste("line ~", terms)), data = g[rows, ])
  g$line_clean[rows] <- resid(m) + coef(m)[1]
}

# Propensity score from the clean line
ps_clean <- glm(win ~ line_clean + I(line_clean^2) + I(line_clean^3) + I(line_clean^4) + I(line_clean^5),
                family = binomial, data = g)
g$pscore_clean <- predict(ps_clean, newdata = g, type = "response")

# ============================================
# STEP 2c: One row per team-season, merged with college data
# Add up games into season totals (do-file lines 161-210)
# Recode BCS status (do-file lines 283-286)
# ============================================

seasons <- g %>%
  group_by(teamname, season) %>%
  summarise(seasonwins  = sum(win, na.rm = TRUE),
            seasongames = sum(!is.na(win)),
            exp_wins    = sum(pscore_clean, na.rm = TRUE),
            bcs         = mean(bcs),
            .groups = "drop") %>%
  rename(year = season) %>%
  mutate(bcs = case_when(teamname %in% c("Cincinnati", "Louisville", "South Florida", "Connecticut") ~ 0,
                         teamname == "Temple" ~ 1,
                         TRUE ~ bcs))

panel <- inner_join(seasons, college, by = c("teamname", "year"))

nrow(seasons)
nrow(panel)

# ============================================
# STEP 2d: Applicants
# Applicants = male + female, shifted to match reporting dates
# (do-file lines 241-247 and 257-262, 268)
# ============================================

panel <- panel %>%
  arrange(teamname, year) %>%
  group_by(teamname) %>%
  mutate(apps_raw   = applicants_male + applicants_female,
         next_ok    = lead(year) == year + 1,
         apps_a     = ifelse(!(appdate %in% 1) & !is.na(apps_raw), apps_raw,
                             ifelse(lead(appdate) %in% 1 & next_ok %in% TRUE, lead(apps_raw), NA)),
         applicants = ifelse(next_ok %in% TRUE, lead(apps_a), NA)) %>%
  ungroup()

summary(panel$applicants)


# ============================================
# STEP 2e: Table 1 (summary statistics by BCS status)
# Targets: paper Table 1, page 121
# ============================================
table1 <- panel %>%
  group_by(bcs) %>%
  summarise(wins_mean = mean(seasonwins),
            wins_sd   = sd(seasonwins),
            wins_n    = n(),
            exp_mean  = mean(exp_wins),
            exp_sd    = sd(exp_wins),
            don_mean  = mean(alumni_ops_athletics / 1000, na.rm = TRUE),
            don_sd    = sd(alumni_ops_athletics / 1000, na.rm = TRUE),
            don_n     = sum(!is.na(alumni_ops_athletics)),
            app_mean  = mean(applicants, na.rm = TRUE),
            app_sd    = sd(applicants, na.rm = TRUE),
            app_n     = sum(!is.na(applicants)))

print(table1, width = Inf)

# ============================================
# STEP 2f: Check Table 1 N using last season's wins
# ============================================

panel <- panel %>%
  arrange(teamname, year) %>%
  group_by(teamname) %>%
  mutate(lag_seasonwins = ifelse(lag(year) == year - 1, lag(seasonwins), NA)) %>%
  ungroup()

panel %>% filter(!is.na(lag_seasonwins)) %>% count(bcs)

# ============================================
# STEP 2g: Table 1 wins rows using last season's values
# ============================================
# Create last season's expected wins
panel <- panel %>%
  arrange(teamname, year) %>%
  group_by(teamname) %>%
  mutate(lag_exp_wins = ifelse(lag(year) == year - 1, lag(exp_wins), NA)) %>%
  ungroup()

# Table 1 wins rows (paper sample: team-seasons with last season's wins)
table1_wins <- panel %>%
  filter(!is.na(lag_seasonwins)) %>%
  group_by(bcs) %>%
  summarise(wins_mean = mean(lag_seasonwins),
            wins_sd   = sd(lag_seasonwins),
            exp_mean  = mean(lag_exp_wins),
            exp_sd    = sd(lag_exp_wins),
            n         = n())

table1_wins

# ============================================
# STEP 3 prep: Read the authors' regression code
# ============================================

do_lines <- readLines("anderson_data/generate tables.do")

# Find and print the main_results program
start <- grep("program define main_results", do_lines)[1]
writeLines(do_lines[start:(start + 200)])

# Find and print the Table 3 block
t3 <- grep("Table 3", do_lines)
writeLines(do_lines[t3[length(t3)]:(t3[length(t3)] + 20)])


grep("main_results", do_lines)


# ============================================
# STEP 3a: IPW weights for the STE model
# weight = 1 / probability of the team's actual win-loss sequence
# (do-file lines 288-307)
# ============================================

ipw <- g %>%
  mutate(p_actual = ifelse(is.na(win) | is.na(pscore), 1,
                           win * pscore + (1 - win) * (1 - pscore))) %>%
  group_by(teamname, season) %>%
  summarise(ipw_weight = 1 / prod(p_actual), .groups = "drop") %>%
  rename(year = season)

panel <- left_join(panel, ipw, by = c("teamname", "year"))

summary(panel$ipw_weight)

# ============================================
# STEP 3b: Lags and outcome for the STE regression
# (do-file lines 216-224, 275-281, 118-125 of main_results)
# ============================================

panel <- panel %>%
  arrange(teamname, year) %>%
  group_by(teamname) %>%
  mutate(lag3_seasonwins  = ifelse(lag(year, 3) == year - 3, lag(seasonwins, 3), NA),
         lag_seasongames  = ifelse(lag(year, 1) == year - 1, lag(seasongames, 1), NA),
         lag3_seasongames = ifelse(lag(year, 3) == year - 3, lag(seasongames, 3), NA),
         lag_ipw_weight   = ifelse(lag(year, 1) == year - 1, lag(ipw_weight, 1), NA),
         lag2_donations   = ifelse(lag(year, 2) == year - 2, lag(alumni_ops_athletics, 2), NA),
         dY               = alumni_ops_athletics - lag2_donations,
         rseasonwins      = lag_seasonwins - lag3_seasonwins) %>%
  ungroup()

summary(panel$dY)
summary(panel$rseasonwins)


# ============================================
# STEP 3c: STE regression (Table 3, STE column)
# Target: 191.2 (65.0), N = 616  [in dollars: ~191,200]
# (main_results line 126; Table 3 block)
# ============================================

# Trimming cutoff: 90th percentile of the IPW weights
cutoff <- quantile(panel$lag_ipw_weight, 0.90, type = 2, na.rm = TRUE)

# Weighted regression with year fixed effects, clustered by school
ste <- feols(dY ~ rseasonwins + lag3_seasonwins + lag_seasongames + lag3_seasongames + factor(year),
             data    = filter(panel, lag_ipw_weight < cutoff),
             weights = ~lag_ipw_weight,
             cluster = ~teamname)

coeftable(ste)["rseasonwins", ]
nobs(ste)

# ============================================
# STEP 4a: Noise exercise - pure random noise
# Add noise to dY, re-run STE regression 200 times per noise level
# ============================================

# Exact estimation sample from Step 3 (the 616 rows)
est_data <- filter(panel, lag_ipw_weight < cutoff)
est <- est_data[obs(ste), ]

# SD of the outcome change
sd_dY <- sd(est$dY)

# Function: run the STE regression on a new outcome, return estimate and p-value
run_ste <- function(y) {
  d <- est
  d$y_noise <- y
  m <- feols(y_noise ~ rseasonwins + lag3_seasonwins + lag_seasongames + lag3_seasongames + factor(year),
             data = d, weights = ~lag_ipw_weight, cluster = ~teamname, notes = FALSE)
  ct <- coeftable(m)["rseasonwins", ]
  c(est = unname(ct[1]), p = unname(ct[4]))
}

# Run 200 times for each noise size
set.seed(123)
results_a <- data.frame()
for (k in c(0.5, 1, 2)) {
  for (r in 1:200) {
    out <- run_ste(est$dY + rnorm(nrow(est), mean = 0, sd = k * sd_dY))
    results_a <- rbind(results_a, data.frame(noise = k, est = out["est"], p = out["p"]))
  }
}

# Summarize
results_a %>%
  group_by(noise) %>%
  summarise(mean_est  = mean(est),
            sd_est    = sd(est),
            share_sig = mean(p < 0.05))


# ============================================
# STEP 4b: Noise correlated with expected wins vs unexpected wins
# ============================================

# Standardized expected and unexpected wins (last season)
est <- est %>%
  mutate(exp_z   = as.numeric(scale(lag_exp_wins)),
         unexp_z = as.numeric(scale(lag_seasonwins - lag_exp_wins)))

# Run 200 times for each type of correlated noise
set.seed(123)
results_b <- data.frame()
for (v in c("exp_z", "unexp_z")) {
  for (r in 1:200) {
    noise <- 0.5 * sd_dY * est[[v]] + rnorm(nrow(est), mean = 0, sd = sd_dY)
    out <- run_ste(est$dY + noise)
    results_b <- rbind(results_b, data.frame(type = v, est = out["est"], p = out["p"]))
  }
}

# Summarize
results_b %>%
  group_by(type) %>%
  summarise(mean_est  = mean(est),
            sd_est    = sd(est),
            share_sig = mean(p < 0.05))

# ============================================
# STEP 4c: Balance check - is treatment related to expected wins?
# ============================================

# Sample without trimming (same variables required)
untrim <- panel %>%
  filter(!is.na(dY), !is.na(rseasonwins), !is.na(lag3_seasongames),
         !is.na(lag_seasongames), !is.na(lag_ipw_weight)) %>%
  mutate(exp_z = as.numeric(scale(lag_exp_wins)))

f <- exp_z ~ rseasonwins + lag3_seasonwins + lag_seasongames + lag3_seasongames + factor(year)

b_none    <- feols(f, data = est,    cluster = ~teamname, notes = FALSE)
b_trim    <- feols(f, data = est,    weights = ~lag_ipw_weight, cluster = ~teamname, notes = FALSE)
b_untrim  <- feols(f, data = untrim, weights = ~lag_ipw_weight, cluster = ~teamname, notes = FALSE)

rbind(no_weights = coeftable(b_none)["rseasonwins", 1:2],
      ipw_trimmed = coeftable(b_trim)["rseasonwins", 1:2],
      ipw_untrimmed = coeftable(b_untrim)["rseasonwins", 1:2])

# ============================================
# STEP 5a: Stress tests - re-run STE with alternative outcomes
# Replace donations with Y_alt1-Y_alt5, rebuild dY, same regression
# ============================================

stress <- data.frame()

for (k in 1:5) {
  y_name <- paste0("Y_alt", k)
  
  d <- panel %>%
    arrange(teamname, year) %>%
    group_by(teamname) %>%
    mutate(y_alt   = .data[[y_name]],
           lag2_y  = ifelse(lag(year, 2) == year - 2, lag(y_alt, 2), NA),
           dY_alt  = y_alt - lag2_y) %>%
    ungroup() %>%
    filter(lag_ipw_weight < cutoff)
  
  m <- feols(dY_alt ~ rseasonwins + lag3_seasonwins + lag_seasongames + lag3_seasongames + factor(year),
             data = d, weights = ~lag_ipw_weight, cluster = ~teamname, notes = FALSE)
  
  ct <- coeftable(m)["rseasonwins", ]
  stress <- rbind(stress, data.frame(outcome = y_name,
                                     estimate = ct[1] / 1000,
                                     se = ct[2] / 1000,
                                     N = nobs(m)))
}

stress


# ============================================
# STEP 5b: How does each Y_alt differ from the original?
# ============================================

check <- panel %>%
  filter(!is.na(alumni_ops_athletics)) %>%
  mutate(unexp = lag_seasonwins - lag_exp_wins)

round(sapply(1:5, function(k) {
  diff <- check[[paste0("Y_alt", k)]] - check$alumni_ops_athletics
  c(share_changed = mean(diff != 0, na.rm = TRUE),
    sd_diff_000   = sd(diff, na.rm = TRUE) / 1000,
    cor_unexpected = cor(diff, check$unexp, use = "complete.obs"),
    cor_expected   = cor(diff, check$lag_exp_wins, use = "complete.obs"),
    cor_bcs        = cor(diff, check$bcs, use = "complete.obs"),
    cor_bowl       = cor(diff, check$X_suggested, use = "complete.obs"))
}), 3)


# ============================================
# STEP 5c: Diagnostics for Y_alt3, Y_alt4, Y_alt5 (and original)
# ============================================

# Build the outcome changes for a given version (0 = original)
make_d <- function(k) {
  y_name <- if (k == 0) "alumni_ops_athletics" else paste0("Y_alt", k)
  panel %>%
    arrange(teamname, year) %>%
    group_by(teamname) %>%
    mutate(y       = .data[[y_name]],
           dY_alt  = y - ifelse(lag(year, 2) == year - 2, lag(y, 2), NA),
           dY_later = ifelse(lead(year, 1) == year + 1, lead(y, 1), NA) -
             ifelse(lag(year, 2) == year - 2, lag(y, 2), NA)) %>%
    ungroup() %>%
    filter(lag_ipw_weight < cutoff)
}

ctrl <- dY_alt ~ rseasonwins + lag3_seasonwins + lag_seasongames + lag3_seasongames + factor(year)

# Run the baseline and the three diagnostics for one version
diag <- function(k) {
  d <- make_d(k)
  base   <- feols(ctrl, d, weights = ~lag_ipw_weight, cluster = ~teamname, notes = FALSE)
  twoway <- feols(ctrl, d, weights = ~lag_ipw_weight, cluster = ~teamname + year, notes = FALSE)
  expc   <- feols(update(ctrl, . ~ . + lag_exp_wins), d, weights = ~lag_ipw_weight, cluster = ~teamname, notes = FALSE)
  later  <- feols(update(ctrl, dY_later ~ .), d, weights = ~lag_ipw_weight, cluster = ~teamname, notes = FALSE)
  c(estimate        = unname(coef(base)["rseasonwins"]),
    se_school       = unname(se(base)["rseasonwins"]),
    se_school_year  = unname(se(twoway)["rseasonwins"]),
    est_exp_control = unname(coef(expc)["rseasonwins"]),
    est_later       = unname(coef(later)["rseasonwins"])) / 1000
}

round(sapply(c(original = 0, alt3 = 3, alt4 = 4, alt5 = 5), diag), 1)

# ============================================
# STEP 5d: X_suggested - add bowl game control
# ============================================

d0 <- make_d(0)

m_base <- feols(ctrl, d0, weights = ~lag_ipw_weight, cluster = ~teamname, notes = FALSE)
m_bowl <- feols(update(ctrl, . ~ . + X_suggested), d0, weights = ~lag_ipw_weight, cluster = ~teamname, notes = FALSE)

etable(m_base, m_bowl, keep = c("rseasonwins", "X_suggested"))