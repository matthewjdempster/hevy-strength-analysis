# Does My Training Work? A Hypothesis-Testing Case Study in R

**Matthew Dempster** · matthewjdempster303@gmail.com

A four-month self-tracking study (February to June 2026). I logged every set I lifted in the Hevy app, **704 sets across 36 workouts**, then tested six hypotheses about my training using the statistical methods from my Advanced Data Analytics for Business module.

**Key results**
- My strength rose by about **0.6% a week** across all lifts (multilevel model, p = 0.03), roughly 10% over the study period.
- A 3-week break early in the study (19 Feb – 10 Mar) acted as a **natural experiment**: it had no measurable effect on strength (Wilcoxon signed-rank, p = 0.76).
- **PCA and k-means clustering** showed that three of my workout labels ("Push", "Pull" and "Chest & back") described essentially the same session.

**Why it matters beyond the gym:** the same methods answer everyday business questions. A before-and-after test (H4) is how you evaluate a price change or a campaign, and clustering (H6) is how you segment customers by what they actually do rather than how they are labelled.

**If I ran the study again:** I'd plan it as a true experiment, for example alternating two training programmes in fixed blocks of weeks so the comparison is controlled. I'd also run it for longer to increase statistical power, and log effort (RPE) for every set.

## Hypotheses and results

Significance level α = 0.05.

| # | Hypothesis (H₁) | Test | Result | p | Decision |
|---|---|---|---|---|---|
| H1 | Consistent training increased my strength | Multilevel model: log(e1RM) ~ weeks + (1 \| exercise) | +0.62% per week (95% CI 0.07–1.17%) | 0.03 | Reject H₀ |
| H2 | More rest days before a session improve performance | Multilevel model, adding rest days and controlling for time | +0.74% per rest day | 0.23 | Fail to reject H₀ |
| H3 | Reps fall across sets at the same weight (fatigue) | Friedman test, 105 exercise-sessions | Mean reps 9.31 → 9.11 → 8.95; Kendall's W = 0.09 | < 0.001 | Reject H₀ |
| H4 | A 3-week break (19 Feb – 10 Mar) reduced strength | Wilcoxon signed-rank, 14 paired lifts (paired t-test as check) | Median change 0.0% | 0.76 | Fail to reject H₀ |
| H5 | Lifts trained more often improve faster | Spearman correlation, 15 lifts | ρ = −0.10 | 0.64 | Fail to reject H₀ |
| H6 | My session labels match the training I actually did *(exploratory)* | PCA + k-means clustering (35 sessions), Fisher's exact test | 5 clusters; Adjusted Rand Index = 0.37 | < 0.001 | Reject H₀ |

**What this means**
- **H1:** across all lifts together, strength rose by about 0.6% a week, roughly 10% over the 4 months. Using log(e1RM) makes the effect a percentage, so light and heavy lifts can be compared on one scale.
- **H3:** fatigue is statistically significant but small (W = 0.09). Reps drop by about 0.4 across three sets, which suggests rest between sets is mostly sufficient.
- **H6 (exploratory):** PCA reduced 10 session measures to 3 components (71% of variance): PC1 separates shoulders and arms work from heavier chest and back work, PC2 separates leg days from upper-body days, and PC3 picks out long sessions. K-means found 5 types of session. My labels are significantly related to these groups, but only partly match them (ARI = 0.37). "Legs" and "Shoulders & arms" sessions each formed their own group, while sessions I called "Push", "Pull" and "Chest & back" mostly fell into the same group, so in practice they were similar workouts. With 35 sessions this describes patterns in my data rather than proving anything general.
- **H2, H4, H5: no evidence found.** More rest days before a session did not predict better performance, a 3-week break did not measurably cost strength, and training a lift more often did not mean faster gains. H4 and H5 rely on only 14–15 lifts, so these tests have low power: "no evidence" does not mean "no effect".

## Descriptive findings

- **5 of 15 regularly trained lifts show a statistically significant strength gain** (linear regression of estimated 1-rep max on time, p < 0.05). JM Press (+50%), Bent Over Row (+50%), Dumbbell Shoulder Press (+33%), Leg Extension (+20%) and Preacher Curl (+17%).
- **Several lifts have plateaued or dipped** (Lat Pulldown (Cable), Seated Dip Machine, Lying Leg Curl, Dumbbell Hammer Curl). Next step: add progressive overload to these lifts, or swap them for other exercises.
- **Session length strongly predicts volume** (Pearson r = 0.68, p < 0.001). Longer sessions went with more total work. This is a correlation, so it shows an association, not that session length causes higher volume.
- **Volume differs by session type** (one-way ANOVA F = 6.1, p < 0.001; confirmed by Kruskal-Wallis, p = 0.015). Full-body and combined sessions average around 11–12 tonnes, against about 4.7 tonnes for shoulders & arms days.
- **Consistency:** volume peaked in mid-April (about 41 tonnes across 4 workouts) and fell to 8–13 tonnes a week in May. 3 of the 18 weeks had no workouts.

![Strength progression](outputs/03_strength_progression.png)

![PCA biplot](outputs/08_pca_biplot_clusters.png)

## Method

| Step | What I did |
|---|---|
| Cleaning | Parsed timestamps; removed 10 warm-up sets; set a 0-minute session (logged afterwards) to missing; excluded 6 sets with a different cable setup (noted in the app) from the progression analysis. |
| Feature engineering | Volume (weight × reps); estimated 1RM (Epley formula); muscle-group and session-type classification from free-text names. |
| Hypothesis testing | Multilevel models (`lme4` / `lmerTest`); Friedman test with Kendall's W effect size; PCA on standardised session profiles, k-means (k chosen by silhouette width), Fisher's exact test and Adjusted Rand Index; Wilcoxon signed-rank and paired t-test; Spearman correlation. |
| Descriptive analysis | Weekly aggregation (including zero-workout weeks); one regression per exercise (`group_modify` + `broom`); Pearson correlation; one-way ANOVA with a Kruskal-Wallis check for small groups. |
| Output | 8 charts (ggplot2) and 7 summary tables, saved to `outputs/`. |

**Limitations:** this is an observational study, not a controlled experiment, so it shows associations rather than causes; small sample sizes per exercise (7–11 sessions); estimated 1RM is an approximation that is less accurate above about 10 reps; data comes from one person, so the results are not general.

## How to run

1. Download or clone this repository.
2. Open `analysis.R` in RStudio and click **Source**.

That's all. The script finds its own folder and installs any missing packages the first time it runs. Charts appear in the Plots pane and are saved to `outputs/`. (Opening `hevy-strength-analysis.Rproj` first also works.)

From a terminal: `Rscript analysis.R`

To analyse your own training, replace `data/workouts.csv` with your own Hevy export (Settings → Export & Import Data → Export Workouts).

## Project structure

```
hevy-strength-analysis/
├── analysis.R                   # the full analysis, run top to bottom
├── hevy-strength-analysis.Rproj # RStudio project file
├── README.md
├── data/
│   └── workouts.csv             # raw Hevy export (one row per set)
└── outputs/                     # created by the script
    ├── 01_weekly_volume.png ... 08_pca_biplot_clusters.png
    └── *.csv                    # summary and hypothesis-result tables
```

**Tools:** R, tidyverse, ggplot2, broom, lme4/lmerTest
