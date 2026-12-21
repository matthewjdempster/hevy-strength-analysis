# =============================================================================
# Strength Training Analysis: Hevy workout log (Feb - Jun 2026)
# Author: Matthew Dempster
#
# Question: Is my training working, which lifts are improving fastest,
#           and what drives how much work I get done in a session?
#
# Data: Hevy app export (workouts.csv). One row per set: 704 sets,
#       36 workouts, 7 Feb - 3 Jun 2026.
#
# How to run: open analysis.R in RStudio and click Source (or Ctrl/Cmd +
# Shift + S). The script finds its own folder and installs any missing
# packages, so it runs however the folder was downloaded or opened.
# Charts appear in the Plots pane (use the arrows to flick between them)
# and are also saved to the outputs/ folder with the summary tables.
# =============================================================================


# ---- 0. Setup: packages and project folder ---------------------------------
# Missing packages are installed automatically the first time you run this.
packages <- c("dplyr", "readr", "tidyr", "stringr", "lubridate",
              "ggplot2", "broom", "lme4", "lmerTest", "rstudioapi")
missing <- packages[!packages %in% rownames(installed.packages())]
if (length(missing) > 0) install.packages(missing)

library(dplyr)
library(readr)
library(tidyr)
library(stringr)
library(lubridate)
library(ggplot2)
library(broom)
library(lmerTest)   # multilevel models (lme4) with p-values

# Find the project folder automatically, so the script runs however it is
# opened: as an RStudio project, with Source, or with Rscript from a terminal.
find_project_dir <- function() {
  if (file.exists("data/workouts.csv")) return(getwd())
  candidates <- character(0)
  # 1. Running in RStudio: use the folder of the open script
  if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
    path <- tryCatch(rstudioapi::getSourceEditorContext()$path, error = function(e) "")
    if (nzchar(path)) candidates <- c(candidates, dirname(path))
  }
  # 2. Run with source("analysis.R") or Rscript analysis.R
  ofile <- tryCatch(sys.frame(1)$ofile, error = function(e) NULL)
  if (!is.null(ofile)) candidates <- c(candidates, dirname(ofile))
  file_arg <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
  if (length(file_arg) > 0) candidates <- c(candidates, dirname(file_arg))
  for (dir in candidates) {
    if (file.exists(file.path(dir, "data", "workouts.csv"))) return(normalizePath(dir))
  }
  stop("Can't find data/workouts.csv. Make sure analysis.R is inside the ",
       "hevy-strength-analysis folder, next to the data/ folder, then open ",
       "hevy-strength-analysis.Rproj and run the script again.")
}
setwd(find_project_dir())
cat("Working in:", getwd(), "\n")

dir.create("outputs", showWarnings = FALSE)
theme_set(theme_minimal(base_size = 12))


# ---- 1. Load and inspect -----------------------------------------------------
raw <- read_csv("data/workouts.csv", show_col_types = FALSE)

glimpse(raw)
cat("Rows (sets):", nrow(raw), "\n")
cat("Set types:\n"); print(count(raw, set_type))

# distance, duration and RPE are empty in this export, so they are dropped.
colSums(!is.na(raw[, c("distance_km", "duration_seconds", "rpe")]))


# ---- 2. Clean and enrich -----------------------------------------------------
sets <- raw %>%
  mutate(
    start   = dmy_hm(start_time),
    end     = dmy_hm(end_time),
    date    = as_date(start),
    workout_id = paste(title, start_time),        # unique key per session
    # Session length in minutes. A 0-minute session means it was logged
    # afterwards (e.g. "Yesterday Push"), so it is set to NA, not 0.
    duration_min = as.numeric(difftime(end, start, units = "mins")),
    duration_min = if_else(duration_min <= 0, NA_real_, duration_min),
    is_bodyweight = is.na(weight_kg),
    volume_kg = weight_kg * reps,                  # NA for bodyweight sets
    # Estimated one-rep max (Epley formula): lets sets with different
    # weight/rep combinations be compared on one strength scale.
    e1rm_kg = weight_kg * (1 + reps / 30),
    # Map each exercise to a muscle group with keyword rules
    muscle_group = case_when(
      str_detect(exercise_title, "Leg|Squat|Deadlift|Calf|Hip") ~ "Legs",
      str_detect(exercise_title, "Curl")                          ~ "Biceps & forearms",
      str_detect(exercise_title, "Tricep|Skullcrusher|JM Press|Dip Machine") ~ "Triceps",
      str_detect(exercise_title, "Shoulder Press|Lateral Raise|Rear Delt|Reverse Fly|Face Pull|Upright Row|Shrug") ~ "Shoulders",
      str_detect(exercise_title, "Row|Pulldown|Pull Up")          ~ "Back",
      str_detect(exercise_title, "Bench|Chest|Fly|Butterfly|Dip") ~ "Chest",
      str_detect(exercise_title, "Knee Raise|Twist")              ~ "Core",
      TRUE ~ "Other"
    ),
    # Group free-text workout titles into consistent session types
    t = str_to_lower(title),
    session_type = case_when(
      str_detect(t, "full body")                          ~ "Full body",
      str_detect(t, "leg") & str_detect(t, "shoulder")    ~ "Shoulders & legs",
      str_detect(t, "leg")                                ~ "Legs",
      str_detect(t, "chest") & str_detect(t, "back")      ~ "Chest & back",
      str_detect(t, "push|chest")                         ~ "Push",
      str_detect(t, "pull|back")                          ~ "Pull",
      str_detect(t, "shoulder|arm")                       ~ "Shoulders & arms",
      TRUE                                                ~ "Unlabelled"
    )
  ) %>%
  select(-t)

# Data-quality checks
cat("\nExercises mapped to 'Other':\n")
print(sets %>% filter(muscle_group == "Other") %>% distinct(exercise_title))
cat("\nSessions with no usable duration:\n")
print(sets %>% filter(is.na(duration_min)) %>% distinct(title, date))

# Working sets only: warm-ups are excluded from all training analysis
working <- sets %>% filter(set_type != "warmup")


# ---- 3. Session-level summary ------------------------------------------------
sessions <- working %>%
  group_by(workout_id, title, session_type, date, duration_min) %>%
  summarise(
    sets       = n(),
    exercises  = n_distinct(exercise_title),
    volume_kg  = sum(volume_kg, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(date)

overview <- tibble(
  first_session      = min(sessions$date),
  last_session       = max(sessions$date),
  workouts           = nrow(sessions),
  working_sets       = nrow(working),
  total_volume_tonnes = round(sum(sessions$volume_kg) / 1000, 1),
  avg_duration_min   = round(mean(sessions$duration_min, na.rm = TRUE)),
  avg_sets_per_session = round(mean(sessions$sets), 1)
)
print(overview)
write_csv(overview, "outputs/overview.csv")


# ---- 4. Training consistency: workouts and volume per week -------------------
weekly <- sessions %>%
  mutate(week = floor_date(date, "week", week_start = 1)) %>%
  group_by(week) %>%
  summarise(workouts = n(), volume_kg = sum(volume_kg), .groups = "drop") %>%
  # include weeks with no training so gaps show up
  complete(week = seq(min(week), max(week), by = "week"),
           fill = list(workouts = 0, volume_kg = 0))

cat("\nWeeks with zero workouts:", sum(weekly$workouts == 0),
    "of", nrow(weekly), "\n")

p_weekly <- ggplot(weekly, aes(week, volume_kg / 1000)) +
  geom_col(fill = "#2F6B9A") +
  geom_text(aes(label = ifelse(workouts > 0, workouts, "")),
            vjust = -0.4, size = 3.5) +
  labs(title = "Weekly training volume",
       subtitle = "Bar labels = number of workouts that week",
       x = NULL, y = "Volume (tonnes lifted)")
ggsave("outputs/01_weekly_volume.png", p_weekly, width = 9, height = 5, dpi = 150)
print(p_weekly)   # show in the RStudio Plots pane


# ---- 5. Where does the work go? Volume by muscle group -----------------------
muscle_split <- working %>%
  group_by(muscle_group) %>%
  summarise(sets = n(), volume_kg = round(sum(volume_kg, na.rm = TRUE)), .groups = "drop") %>%  mutate(share_of_sets = round(100 * sets / sum(sets), 1)) %>%
  arrange(desc(sets))
print(muscle_split)
write_csv(muscle_split, "outputs/muscle_group_split.csv")

p_muscle <- ggplot(muscle_split, aes(reorder(muscle_group, sets), sets)) +
  geom_col(fill = "#2F6B9A") +
  geom_text(aes(label = paste0(share_of_sets, "%")), hjust = -0.15, size = 3.5) +
  coord_flip() +
  expand_limits(y = max(muscle_split$sets) * 1.12) +
  labs(title = "Working sets by muscle group", x = NULL, y = "Working sets")
ggsave("outputs/02_muscle_group_split.png", p_muscle, width = 8, height = 5, dpi = 150)
print(p_muscle)   # show in the RStudio Plots pane


# ---- 6. Strength progression: which lifts are improving? ---------------------
# Sets with a setup note (e.g. "Middle cables", "One arm") used a different
# cable or machine setup, so their weights are not comparable with the rest
# of that exercise's history. They are excluded from progression analysis.
cat("\nSets excluded from progression because of a setup note:\n")
print(working %>% filter(!is.na(exercise_notes)) %>%
        count(exercise_title, exercise_notes, date))

# Best estimated 1RM per exercise per session
best_e1rm <- working %>%
  filter(!is_bodyweight, is.na(exercise_notes)) %>%
  group_by(exercise_title, date) %>%
  summarise(e1rm_kg = max(e1rm_kg), .groups = "drop")

# Keep exercises trained in at least 6 separate sessions
key_lifts <- best_e1rm %>%
  count(exercise_title, name = "sessions") %>%
  filter(sessions >= 6)

progress_data <- best_e1rm %>%
  semi_join(key_lifts, by = "exercise_title") %>%
  group_by(exercise_title) %>%
  mutate(weeks = as.numeric(date - min(date)) / 7) %>%
  ungroup()

# One linear regression per exercise: e1RM ~ weeks since first session.
# The slope is the average strength gain in kg per week.
progress_models <- progress_data %>%
  group_by(exercise_title) %>%
  group_modify(~ {
    fit <- lm(e1rm_kg ~ weeks, data = .x)
    tidy(fit) %>%
      filter(term == "weeks") %>%
      transmute(gain_kg_per_week = estimate, p_value = p.value) %>%
      mutate(r_squared = glance(fit)$r.squared,
             sessions  = nrow(.x),
             first_e1rm = first(.x$e1rm_kg),
             last_e1rm  = last(.x$e1rm_kg))
  }) %>%
  ungroup() %>%
  mutate(
    pct_change  = round(100 * (last_e1rm / first_e1rm - 1), 1),
    significant = p_value < 0.05,
    across(c(gain_kg_per_week, r_squared, first_e1rm, last_e1rm), ~ round(.x, 2)),
    p_value = signif(p_value, 2)
  ) %>%
  arrange(desc(pct_change))

print(progress_models, width = Inf)
write_csv(progress_models, "outputs/strength_progression.csv")

p_progress <- ggplot(progress_data, aes(date, e1rm_kg)) +
  geom_point(colour = "#2F6B9A") +
  geom_smooth(method = "lm", se = TRUE, colour = "#D9822B", formula = y ~ x) +
  facet_wrap(~ exercise_title, scales = "free_y") +
  labs(title = "Strength progression on key lifts",
       subtitle = "Best estimated 1-rep max per session (Epley), with linear trend",
       x = NULL, y = "Estimated 1RM (kg)")
ggsave("outputs/03_strength_progression.png", p_progress, width = 12, height = 8, dpi = 150)
print(p_progress)   # show in the RStudio Plots pane


# ---- 7. What drives session volume? ------------------------------------------
# (a) Correlation: do longer sessions mean more work done?
timed <- sessions %>% filter(!is.na(duration_min))
cor_test <- cor.test(timed$duration_min, timed$volume_kg, method = "pearson")
print(cor_test)

p_duration <- ggplot(timed, aes(duration_min, volume_kg / 1000)) +
  geom_point(aes(colour = session_type), size = 2.5) +
  geom_smooth(method = "lm", se = TRUE, colour = "grey30", formula = y ~ x) +
  labs(title = "Session length vs volume lifted",
       subtitle = sprintf("Pearson r = %.2f, p %s", cor_test$estimate,
                          format.pval(cor_test$p.value, digits = 2, eps = 0.001)),
       x = "Session length (minutes)", y = "Volume (tonnes)", colour = "Session type")
ggsave("outputs/04_duration_vs_volume.png", p_duration, width = 9, height = 5, dpi = 150)
print(p_duration)   # show in the RStudio Plots pane

# (b) Does volume differ by session type? One-way ANOVA, with a
#     Kruskal-Wallis test as a check because the groups are small.
print(count(sessions, session_type))
anova_fit <- aov(volume_kg ~ session_type, data = sessions)
print(summary(anova_fit))
print(kruskal.test(volume_kg ~ session_type, data = sessions))

volume_by_type <- sessions %>%
  group_by(session_type) %>%
  summarise(sessions = n(),
            mean_volume_kg = round(mean(volume_kg)),
            mean_sets = round(mean(sets), 1), .groups = "drop") %>%
  arrange(desc(mean_volume_kg))
print(volume_by_type)
write_csv(volume_by_type, "outputs/volume_by_session_type.csv")

p_type <- ggplot(sessions, aes(reorder(session_type, volume_kg, median), volume_kg / 1000)) +
  geom_boxplot(fill = "#DCE8F2", outlier.shape = NA) +
  geom_jitter(width = 0.15, colour = "#2F6B9A", size = 2) +
  coord_flip() +
  labs(title = "Volume per session by session type",
       x = NULL, y = "Volume (tonnes)")
ggsave("outputs/05_volume_by_session_type.png", p_type, width = 9, height = 5, dpi = 150)
print(p_type)   # show in the RStudio Plots pane


# ---- 8. Hypothesis tests -----------------------------------------------------
# Significance level for all tests: alpha = 0.05.
# Caveat: this is a single-person case study with small samples per lift,
# so results describe my training, not people in general.

# ---- H1. Consistent training increased my strength (multilevel model) ------
# H0: estimated 1RM does not change over time.
# H1: estimated 1RM increases over time.
# Each lift has a different starting strength, so a multilevel model with a
# random intercept per exercise is used. The outcome is log(e1RM), so the
# weeks coefficient is a percentage change per week, comparable across lifts.
h1_data <- progress_data %>%
  mutate(weeks_total = as.numeric(date - min(working$date)) / 7)

h1_model <- lmer(log(e1rm_kg) ~ weeks_total + (1 | exercise_title), data = h1_data)
print(summary(h1_model))

# coefficient table: Estimate, Std. Error, df, t value, Pr(>|t|)
h1_coef <- coef(summary(h1_model))["weeks_total", ]
h1 <- list(estimate = h1_coef[["Estimate"]], p.value = h1_coef[["Pr(>|t|)"]])
h1_pct_per_week <- 100 * (exp(h1$estimate) - 1)
h1_ci <- 100 * (exp(confint(h1_model, parm = "weeks_total", method = "Wald")) - 1)
cat(sprintf("H1: strength changes by %.2f%% per week (95%% CI %.2f to %.2f), p = %s\n",
            h1_pct_per_week, h1_ci[1], h1_ci[2], format.pval(h1$p.value, digits = 2)))


# ---- H2. More recovery days = better performance -----------------------------
# H0: days of rest since that muscle group was last trained do not predict e1RM.
# H1: more rest days predict a higher e1RM (controlling for overall progress).
# Rest gaps over 14 days are excluded: they are breaks, tested in H4.
muscle_dates <- working %>% distinct(muscle_group, date) %>% arrange(muscle_group, date) %>%
  group_by(muscle_group) %>%
  mutate(rest_days = as.numeric(date - lag(date))) %>% ungroup()

h2_data <- h1_data %>%
  left_join(distinct(working, exercise_title, muscle_group), by = "exercise_title") %>%
  left_join(muscle_dates, by = c("muscle_group", "date")) %>%
  filter(!is.na(rest_days), rest_days <= 14)

h2_model <- lmer(log(e1rm_kg) ~ weeks_total + rest_days + (1 | exercise_title), data = h2_data)
print(summary(h2_model))
h2_coef <- coef(summary(h2_model))["rest_days", ]
h2 <- list(estimate = h2_coef[["Estimate"]], p.value = h2_coef[["Pr(>|t|)"]])
cat(sprintf("H2: each extra rest day changes e1RM by %.2f%%, p = %s (n = %d lift-sessions)\n",
            100 * (exp(h2$estimate) - 1), format.pval(h2$p.value, digits = 2), nrow(h2_data)))


# ---- H3. Fatigue within a session: reps drop across sets ---------------------
# H0: reps are the same in set 1, 2 and 3. H1: reps differ (expected to fall).
# Uses exercises done for exactly 3 working sets at the same weight, so the
# only thing changing across sets is fatigue. Friedman test (non-parametric
# repeated measures) because reps are small whole numbers.
h3_data <- working %>%
  filter(!is_bodyweight) %>%
  group_by(workout_id, exercise_title) %>%
  filter(n() == 3, n_distinct(weight_kg) == 1) %>%
  mutate(set_number = factor(row_number()),
         block = cur_group_id()) %>%
  ungroup()

h3_test <- friedman.test(reps ~ set_number | block, data = h3_data)
print(h3_test)
h3_summary <- h3_data %>% group_by(set_number) %>%
  summarise(mean_reps = round(mean(reps), 2), .groups = "drop")
print(h3_summary)
# Kendall's W effect size: how consistent the rep drop is across exercises
h3_w <- unname(h3_test$statistic) / (n_distinct(h3_data$block) * (3 - 1))
cat(sprintf("H3: Friedman chi-squared = %.1f, p = %s, Kendall's W = %.2f (%d exercise-sessions)\n",
            h3_test$statistic, format.pval(h3_test$p.value, digits = 2), h3_w,
            n_distinct(h3_data$block)))

p_fatigue <- ggplot(h3_data, aes(set_number, reps, group = block)) +
  geom_line(alpha = 0.15, colour = "#2F6B9A") +
  stat_summary(aes(group = 1), fun = mean, geom = "line", colour = "#D9822B", linewidth = 1.3) +
  stat_summary(aes(group = 1), fun = mean, geom = "point", colour = "#D9822B", size = 3) +
  labs(title = "Reps drop slightly across sets at the same weight",
       subtitle = "Each faint line = one exercise in one session; orange = average",
       x = "Set number", y = "Reps")
ggsave("outputs/06_within_session_fatigue.png", p_fatigue, width = 8, height = 5, dpi = 150)
print(p_fatigue)   # show in the RStudio Plots pane


# ---- H4. The three-week break cost strength ----------------------------------
# No training between 19 Feb and 10 Mar 2026 (19 days).
# H0: e1RM straight after the break equals e1RM straight before it.
# H1: e1RM is lower after the break.
# Paired design: each lift's last session before vs first session after.
# Only sessions within 2 weeks either side count, so the comparison is about
# the break itself and not about months of later training.
break_start <- as_date("2026-02-19")
break_end   <- as_date("2026-03-10")

h4_data <- best_e1rm %>%
  mutate(period = case_when(date <= break_start & date >= break_start - 14 ~ "before",
                            date >= break_end   & date <= break_end + 14   ~ "after")) %>%
  filter(!is.na(period)) %>%
  group_by(exercise_title, period) %>%
  slice(if (first(period) == "before") which.max(date) else which.min(date)) %>%
  ungroup() %>%
  select(exercise_title, period, e1rm_kg) %>%
  pivot_wider(names_from = period, values_from = e1rm_kg) %>%
  filter(!is.na(before), !is.na(after)) %>%
  mutate(change_pct = round(100 * (after / before - 1), 1))
print(h4_data)

h4_wilcox <- wilcox.test(h4_data$after, h4_data$before, paired = TRUE,
                         alternative = "less", exact = FALSE)
h4_ttest  <- t.test(h4_data$after, h4_data$before, paired = TRUE, alternative = "less")
print(h4_wilcox); print(h4_ttest)
cat(sprintf("H4: median change after break = %.1f%% across %d lifts; Wilcoxon p = %s, paired t-test p = %s\n",
            median(h4_data$change_pct), nrow(h4_data),
            format.pval(h4_wilcox$p.value, digits = 2), format.pval(h4_ttest$p.value, digits = 2)))


# ---- H5. Lifts trained more often improve faster -----------------------------
# H0: no correlation between number of sessions and rate of gain.
# H1: a positive correlation. Spearman (rank-based) as n is small.
h5_data <- progress_data %>%
  group_by(exercise_title) %>%
  group_modify(~ tidy(lm(log(e1rm_kg) ~ weeks, data = .x)) %>% filter(term == "weeks")) %>%
  ungroup() %>%
  transmute(exercise_title, pct_gain_per_week = 100 * (exp(estimate) - 1)) %>%
  left_join(key_lifts, by = "exercise_title")

h5_test <- cor.test(h5_data$sessions, h5_data$pct_gain_per_week,
                    method = "spearman", alternative = "greater", exact = FALSE)
print(h5_test)
cat(sprintf("H5: Spearman rho = %.2f, p = %s (n = %d lifts)\n",
            h5_test$estimate, format.pval(h5_test$p.value, digits = 2), nrow(h5_data)))


# ---- H6. My session labels reflect the training I actually did --------------
# PCA + k-means clustering (exploratory).
# H0: the data-driven session groups are unrelated to my session labels.
# H1: the groups match my labels (sessions I gave the same name are alike).
# With 35 sessions this is exploratory: it describes patterns in my data,
# it does not prove anything about training in general.

# Step 1: a profile of every session (one row per session)
session_profile <- working %>%
  count(workout_id, muscle_group) %>%
  pivot_wider(names_from = muscle_group, values_from = n,
              names_prefix = "sets_", values_fill = 0) %>%
  left_join(
    working %>%
      group_by(workout_id) %>%
      summarise(duration_min = first(duration_min),
                total_sets   = n(),
                mean_reps    = mean(reps),
                mean_weight  = mean(weight_kg, na.rm = TRUE), .groups = "drop"),
    by = "workout_id") %>%
  left_join(distinct(sessions, workout_id, title, session_type), by = "workout_id") %>%
  filter(!is.na(duration_min))      # drop the session logged afterwards

# total_sets is left out: it is the sum of the sets_ columns, so it would
# add no new information (it is perfectly collinear with them).
pca_vars <- session_profile %>% select(starts_with("sets_"), duration_min,
                                       mean_reps, mean_weight)

# Step 2: PCA on standardised variables (they are on very different scales)
pca <- prcomp(pca_vars, center = TRUE, scale. = TRUE)
print(summary(pca))

pca_variance <- tibble(
  component = paste0("PC", seq_along(pca$sdev)),
  variance_pct = round(100 * pca$sdev^2 / sum(pca$sdev^2), 1)
) %>% mutate(cumulative_pct = cumsum(variance_pct))
print(pca_variance)

pca_loadings <- as_tibble(pca$rotation[, 1:3], rownames = "variable") %>%
  mutate(across(where(is.numeric), ~ round(.x, 2))) %>%
  arrange(desc(abs(PC1)))
print(pca_loadings)
write_csv(pca_loadings, "outputs/pca_loadings.csv")

p_scree <- ggplot(pca_variance, aes(reorder(component, -variance_pct), variance_pct)) +
  geom_col(fill = "#2F6B9A") +
  geom_line(aes(y = cumulative_pct, group = 1), colour = "#D9822B") +
  geom_point(aes(y = cumulative_pct), colour = "#D9822B") +
  labs(title = "PCA: variance explained by each component",
       subtitle = "Bars = each component; orange line = cumulative",
       x = NULL, y = "% of variance")
ggsave("outputs/07_pca_scree.png", p_scree, width = 8, height = 5, dpi = 150)
print(p_scree)   # show in the RStudio Plots pane

# Step 3: k-means on the components that explain about 70% of the variance
n_pcs  <- which(pca_variance$cumulative_pct >= 70)[1]
scores <- pca$x[, 1:n_pcs]
cat("Clustering on the first", n_pcs, "components\n")

# Choose k with the average silhouette width (higher = better-separated groups)
set.seed(42)
sil_by_k <- tibble(k = 2:6) %>%
  rowwise() %>%
  mutate(avg_silhouette = {
    km <- kmeans(scores, centers = k, nstart = 50)
    mean(cluster::silhouette(km$cluster, dist(scores))[, "sil_width"])
  }) %>% ungroup()
print(sil_by_k)
best_k <- sil_by_k$k[which.max(sil_by_k$avg_silhouette)]

set.seed(42)
km <- kmeans(scores, centers = best_k, nstart = 50)
session_profile$cluster <- factor(km$cluster)

# Describe each cluster in plain terms
cluster_profile <- session_profile %>%
  group_by(cluster) %>%
  summarise(sessions = n(), across(c(starts_with("sets_"), duration_min,
                                     total_sets, mean_reps, mean_weight),
                                   ~ round(mean(.x), 1)), .groups = "drop")
print(cluster_profile, width = Inf)
write_csv(cluster_profile, "outputs/cluster_profiles.csv")

# Biplot: sessions as points (coloured by cluster, shaped by my label),
# variables as arrows
pc_df <- as_tibble(pca$x[, 1:2]) %>%
  bind_cols(select(session_profile, title, session_type, cluster))
arrow_scale <- 0.8 * max(abs(pca$x[, 1:2])) / max(abs(pca$rotation[, 1:2]))
arrows_df <- as_tibble(pca$rotation[, 1:2] * arrow_scale, rownames = "variable") %>%
  mutate(variable = str_remove(variable, "^sets_"))

p_biplot <- ggplot(pc_df, aes(PC1, PC2)) +
  geom_segment(data = arrows_df, aes(x = 0, y = 0, xend = PC1, yend = PC2),
               arrow = arrow(length = unit(0.2, "cm")), colour = "grey55") +
  geom_text(data = arrows_df, aes(label = variable), colour = "grey35",
            size = 3.2, vjust = -0.5) +
  geom_point(aes(colour = cluster, shape = session_type), size = 3) +
  scale_shape_manual(values = c(15:18, 3, 4, 8, 6)) +
  labs(title = "PCA biplot of 35 sessions",
       subtitle = sprintf("PC1 = %.0f%% and PC2 = %.0f%% of variance; colour = k-means cluster, shape = my label",
                          pca_variance$variance_pct[1], pca_variance$variance_pct[2]),
       x = sprintf("PC1 (%.0f%%)", pca_variance$variance_pct[1]),
       y = sprintf("PC2 (%.0f%%)", pca_variance$variance_pct[2]),
       colour = "Cluster", shape = "My label")
ggsave("outputs/08_pca_biplot_clusters.png", p_biplot, width = 10, height = 7, dpi = 150)
print(p_biplot)

# Step 4: do the clusters match my labels?
# Cross-tabulation, then Fisher's exact test (expected counts are too small
# for chi-squared; p-value simulated because the table is larger than 2x2).
# "Unlabelled" sessions (titles like "Gym", "Workout") are left out of the test.
label_vs_cluster <- table(session_profile$session_type, session_profile$cluster)
print(label_vs_cluster)

test_data <- session_profile %>% filter(session_type != "Unlabelled")
set.seed(42)
h6_test <- fisher.test(table(test_data$session_type, test_data$cluster),
                       simulate.p.value = TRUE, B = 10000)
print(h6_test)

# Adjusted Rand Index: agreement between two groupings
# (1 = identical, 0 = no better than chance)
adjusted_rand <- function(a, b) {
  tab <- table(a, b); n <- sum(tab)
  sum_comb  <- sum(choose(tab, 2))
  rows <- sum(choose(rowSums(tab), 2)); cols <- sum(choose(colSums(tab), 2))
  expected <- rows * cols / choose(n, 2)
  (sum_comb - expected) / ((rows + cols) / 2 - expected)
}
h6_ari <- adjusted_rand(test_data$session_type, test_data$cluster)
cat(sprintf("H6: %d clusters; Fisher's exact p = %s; Adjusted Rand Index = %.2f\n",
            best_k, format.pval(h6_test$p.value, digits = 2), h6_ari))


# ---- Hypothesis results table --------------------------------------------------
hypothesis_results <- tibble(
  hypothesis = c("H1: Strength increased over time",
                 "H2: More rest days improve performance",
                 "H3: Reps fall across sets (fatigue)",
                 "H4: The 3-week break reduced strength",
                 "H5: More frequent lifts improve faster",
                 "H6: My session labels match what I actually did"),
  test = c("Multilevel model (log e1RM ~ weeks + (1 | exercise))",
           "Multilevel model (+ rest days, controlling for time)",
           "Friedman test",
           "Wilcoxon signed-rank (paired t-test as check)",
           "Spearman correlation",
           "PCA + k-means clustering, Fisher's exact test (exploratory)"),
  result = c(sprintf("%+.2f%% per week", h1_pct_per_week),
             sprintf("%+.2f%% per rest day", 100 * (exp(h2$estimate) - 1)),
             sprintf("Mean reps %s", paste(h3_summary$mean_reps, collapse = " / ")),
             sprintf("Median change %+.1f%% (%d lifts)", median(h4_data$change_pct), nrow(h4_data)),
             sprintf("rho = %.2f (%d lifts)", h5_test$estimate, nrow(h5_data)),
             sprintf("%d clusters; Adjusted Rand Index = %.2f", best_k, h6_ari)),
  p_value = c(h1$p.value, h2$p.value, h3_test$p.value, h4_wilcox$p.value, h5_test$p.value, h6_test$p.value)
) %>%
  mutate(decision = if_else(p_value < 0.05, "Reject H0", "Fail to reject H0"),
         p_value  = format.pval(p_value, digits = 2, eps = 0.001))

print(hypothesis_results, width = Inf)
write_csv(hypothesis_results, "outputs/hypothesis_results.csv")


# ---- 9. Key findings (printed summary) ---------------------------------------
top_lift <- progress_models %>% filter(significant) %>% slice_max(pct_change, n = 1)
n_sig    <- sum(progress_models$significant)

cat("\n================ KEY FINDINGS ================\n")
cat(sprintf("- %d workouts and %d working sets between %s and %s.\n",
            overview$workouts, overview$working_sets,
            format(overview$first_session, "%d %b"), format(overview$last_session, "%d %b %Y")))
cat(sprintf("- %.1f tonnes lifted in total; average session %d minutes.\n",
            overview$total_volume_tonnes, overview$avg_duration_min))
cat(sprintf("- %d of %d weeks had no workouts.\n",
            sum(weekly$workouts == 0), nrow(weekly)))
cat(sprintf("- Biggest statistically significant gain: %s, estimated 1RM up %.1f%%.\n",
            top_lift$exercise_title, top_lift$pct_change))
cat(sprintf("- %d of %d key lifts show a statistically significant upward trend (p < 0.05).\n",
            n_sig, nrow(progress_models)))
cat(sprintf("- Session length vs volume: r = %.2f (p %s).\n",
            cor_test$estimate, format.pval(cor_test$p.value, digits = 2, eps = 0.001)))
cat("\nHypothesis tests (alpha = 0.05):\n")
for (i in seq_len(nrow(hypothesis_results))) {
  cat(sprintf("- %s: %s, p %s -> %s\n",
              hypothesis_results$hypothesis[i], hypothesis_results$result[i],
              ifelse(grepl("<", hypothesis_results$p_value[i]),
                     hypothesis_results$p_value[i],
                     paste("=", hypothesis_results$p_value[i])),
              hypothesis_results$decision[i]))
}
cat("==============================================\n")
