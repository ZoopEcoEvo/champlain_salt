Effects of salinity acclimation on upper thermal limits of Lake
Champlain diaptomid copepods
================
2026-12-10

- [CTmax Data](#ctmax-data)
- [Survival Data](#survival-data)
  - [Sample Sizes](#sample-sizes)
  - [Survival](#survival)
  - [Weibull (accelerated failure time) survival
    model](#weibull-accelerated-failure-time-survival-model)
  - [Predicted survivorship across the salinity
    gradient](#predicted-survivorship-across-the-salinity-gradient)
  - [LC50 Values](#lc50-values)
- [CTmax vs. predicted mortality](#ctmax-vs-predicted-mortality)
- [Body Sizes](#body-sizes)

## CTmax Data

Shown below are the sample sizes for the various salt-treatment
combinations. Fewer experiments were run with Instant Ocean, so the
sample sizes are smaller for this salt.

``` r

species_ctmax_total = ctmax_data %>% 
  group_by(species, salt) %>% 
  count(name = "total")

species_ctmax_collections = ctmax_data %>% 
  select(species, salt, exp_rep) %>% 
  distinct() %>% 
  group_by(species, salt) %>% 
  count(name = "collections")

species_ctmax_mean = ctmax_data %>% 
  group_by(species, salt, exp_rep) %>% 
  count() %>% 
  ungroup() %>% 
  group_by(species, salt) %>% 
  summarise(mean_n = mean(n))

species_ctmax_total %>% 
  inner_join(species_ctmax_collections, by = c("species", "salt")) %>% 
  inner_join(species_ctmax_mean, by = c("species", "salt")) %>% 
  knitr::kable(digits = 2, caption = "Sample size information from the CTmax experiments. Shown here for each species and salt type are the total number of CTmax measurements, the number of collections (i.e. experimental replicates), and the average number of CTmax measurements per replicate")
```

| species    | salt     | total | collections | mean_n |
|:-----------|:---------|------:|------------:|-------:|
| L. minutus | MgCl2    |    51 |           4 |  12.75 |
| L. minutus | NaCl     |    45 |           4 |  11.25 |
| L. sicilis | MgCl2    |    68 |           4 |  17.00 |
| L. sicilis | NaCl     |   121 |           4 |  30.25 |
| L. sicilis | RoadSalt |    70 |           2 |  35.00 |

Sample size information from the CTmax experiments. Shown here for each
species and salt type are the total number of CTmax measurements, the
number of collections (i.e. experimental replicates), and the average
number of CTmax measurements per replicate

A linear mixed effects model was used to examine variation in CTmax as a
function of salt type (Instant Ocean and road salt) and treatment
(control or salt-acclimated). We also examined the interaction between
these factors to determine whether the effect of treatment depended on
the type of salt used. Experiment date was included as a random effect
to control for any differences between collections or experimental
replicates.

``` r
ctmax_model_data = ctmax_data %>% 
  mutate(treatment = case_when(
    dose_group == "Control" ~ "Control",
    dose_group == "Salt" ~ salt))

salt.model = lmer(data = ctmax_model_data,
                  ctmax ~ species * treatment + (1|assay_date))

knitr::kable(car::Anova(salt.model, type = "III"))
```

|                   |      Chisq |  Df | Pr(\>Chisq) |
|:------------------|-----------:|----:|------------:|
| (Intercept)       | 598.191534 |   1 |   0.0000000 |
| species           |   1.981219 |   1 |   0.1592621 |
| treatment         |   7.610403 |   3 |   0.0547886 |
| species:treatment |   9.813249 |   2 |   0.0073974 |

The mixed effects model indicates that there was a significant
interaction between salt type and treatment. We examined this
interaction by calculating the marginal treatment means by salt type.
Shown below, there was no significant difference between treatment
groups in the Instant Ocean experiments, but there was a substantial
difference between treatment groups in the road salt experiments.

``` r
salt.means = emmeans::emmeans(salt.model, ~ treatment | species) %>% emmeans::contrast(method = "trt.vs.ctrl")

knitr::kable(salt.means)
```

| contrast           | species    |  estimate |        SE |       df |   t.ratio |   p.value |
|:-------------------|:-----------|----------:|----------:|---------:|----------:|----------:|
| MgCl2 - Control    | L. minutus | -2.151063 | 1.2054294 | 347.0678 | -1.784479 | 0.1376265 |
| NaCl - Control     | L. minutus | -1.041712 | 1.2893005 | 347.2342 | -0.807967 | 0.6290302 |
| RoadSalt - Control | L. minutus |        NA |        NA |       NA |        NA |        NA |
| MgCl2 - Control    | L. sicilis | -6.930040 | 0.9831198 | 298.8630 | -7.049029 | 0.0000000 |
| NaCl - Control     | L. sicilis | -3.721147 | 0.8163866 | 308.2243 | -4.558069 | 0.0000222 |
| RoadSalt - Control | L. sicilis | -2.122675 | 1.0205412 | 337.0927 | -2.079950 | 0.1005273 |

``` r

ctmax_a = ggplot(ctmax_model_data, aes(x = treatment, y = ctmax)) + 
  facet_wrap(species~., scales = "free_x") + 
  geom_boxplot(outlier.color = NA) + 
  geom_point(size = 1, position = position_jitter(height = 0, width = 0.1)) + 
  labs(x = "Treatment", 
       y = "CTmax (°C)") + 
  theme_matt_facets() + 
  theme(axis.text.x = element_text(angle = 30, hjust = 1))

ctmax_b = salt.means %>% data.frame() %>% 
  mutate(salt = str_remove_all(contrast, " - Control")) |> 
  ggplot(aes(y = salt, x = estimate, colour = species)) + 
  geom_vline(xintercept = 0) + 
  geom_errorbar(aes(xmin = estimate - SE, xmax = estimate + SE),
                width = 0.3, linewidth = 1.8, 
                position = position_dodge(width = 0.4)) + 
  geom_point(size = 4, 
                position = position_dodge(width = 0.4)) + 
  labs(x = "Effect of Salt Treatment \non CTmax (°C)", 
       y = NULL) + 
  theme_matt() + 
  theme(legend.position = "bottom")

ggarrange(ctmax_a, ctmax_b, nrow = 2, 
          labels = "AUTO")
```

<img src="../Figures/report/ctmax-plot-1.png" style="display: block; margin: auto;" />

## Survival Data

### Sample Sizes

``` r

# Tallying up the individual survival data to get total n per species and salt
species_surv_total = surv_data |> 
  ungroup() |>  
  count(species, salt)

species_surv_collections = daily_prop_data %>% 
  filter(hour == 0) %>% 
  select(species, salt, exp_date) %>% 
  distinct() %>% 
  group_by(species, salt) %>% 
  count(name = "replicates")

species_surv_mean = daily_prop_data %>% 
  filter(hour == 0) %>% 
  group_by(species, salt) %>% 
  summarise(mean_n = mean(initial))

species_surv_concentrations = surv_data %>% 
  select(species, salt, exp_date, treatment) |> 
  distinct() |> 
  count(species, salt, exp_date) |> 
  group_by(species, salt) %>% 
  summarise(mean_conditions = mean(n))

species_surv_total %>% 
  inner_join(species_surv_collections, by = c("species", "salt")) %>% 
  inner_join(species_surv_mean, by = c("species", "salt")) %>% 
  inner_join(species_surv_concentrations, by = c("species", "salt")) %>% 
  knitr::kable(digits = 2, caption = "Sample size information from the survivorship experiments. Shown here for each species and salt type are the total number of individuals monitored for survival, the number of collections (i.e. experimental replicates), and the average number of individuals per condition, and the average number of conditions (chloride concentrations) employed during each replicate.")
```

| species         | salt     |   n | replicates | mean_n | mean_conditions |
|:----------------|:---------|----:|-----------:|-------:|----------------:|
| L. minutus      | MgCl2    | 151 |          3 |   5.03 |            9.00 |
| L. minutus      | NaCl     | 177 |          5 |   4.92 |            6.80 |
| L. sicilis      | MgCl2    | 313 |          7 |   4.97 |            8.14 |
| L. sicilis      | NaCl     | 401 |         11 |   4.95 |            6.27 |
| L. sicilis      | RoadSalt | 314 |          2 |  10.13 |            8.00 |
| Skistodiaptomus | MgCl2    |  71 |          2 |   4.44 |            7.00 |
| Skistodiaptomus | NaCl     | 142 |          5 |   4.58 |            5.80 |
| Skistodiaptomus | RoadSalt | 224 |          1 |   4.67 |            8.00 |

Sample size information from the survivorship experiments. Shown here
for each species and salt type are the total number of individuals
monitored for survival, the number of collections (i.e. experimental
replicates), and the average number of individuals per condition, and
the average number of conditions (chloride concentrations) employed
during each replicate.

### Survival

### Weibull (accelerated failure time) survival model

A Weibull AFT model (`survival::survreg()`) was used to examine how salt
type, chloride dose, and species jointly affect survival time.

`L. minutus` was never tested with RoadSalt, so `species:salt` isn’t a
full 3x3 grid – one cell has zero observations. Fitting
`species * salt * est_chloride` directly leaves that cell’s interaction
terms unidentifiable (`NA` coefficients), and `predict.survreg()`
propagates those `NA`s to *every* row’s prediction (`0 * NA = NA` in R,
unlike `predict.lm()`, which degrades gracefully). Collapsing
`species:salt` into a single factor with `drop = TRUE` removes the empty
cell before fitting, so every remaining combination gets its own
identifiable intercept and dose slope.

``` r
surv_model_data = surv_data %>% 
  filter(hour > 0) %>%  # Weibull AFT models time on the log scale; hour == 0 is undefined
  mutate(
    species = factor(species),
    salt = factor(salt),
    exp_date = factor(exp_date), # for clustering, not as a fixed effect -- too many levels
    group = interaction(species, salt, drop = TRUE)
  )
```

Before trusting the parametric fit, we check the Weibull constant-shape
assumption: a roughly straight, parallel set of lines on a complementary
log-log scale supports the Weibull model.

``` r
km_fit = survfit(Surv(hour, ind_surv) ~ species + salt, data = surv_model_data)

ggsurvplot(km_fit, data = surv_model_data, fun = "cloglog", facet.by = "salt")
```

<img src="../Figures/report/weibull-km-check-1.png" style="display: block; margin: auto;" />

``` r
weibull_fit = survreg(
  Surv(hour, ind_surv) ~ group * est_chloride,
  data = surv_model_data,
  dist = "weibull",
  cluster = exp_date
)

stopifnot("Aliased (NA) coefficients -- check for empty species x salt cells" =
            !anyNA(coef(weibull_fit)))

summary(weibull_fit)
## 
## Call:
## survreg(formula = Surv(hour, ind_surv) ~ group * est_chloride, 
##     data = surv_model_data, dist = "weibull", cluster = exp_date)
##                                                Value  Std. Err (Naive SE)     z       p
## (Intercept)                                 7.367150  0.881649   0.557602  8.36 < 2e-16
## groupL. sicilis.MgCl2                       1.580450  0.922251   0.714224  1.71   0.087
## groupSkistodiaptomus.MgCl2                 -1.560799  0.954694   0.632947 -1.63   0.102
## groupL. minutus.NaCl                       -1.111907  1.008972   0.621577 -1.10   0.270
## groupL. sicilis.NaCl                       -0.245473  1.024255   0.626149 -0.24   0.811
## groupSkistodiaptomus.NaCl                  -0.474080  1.056628   0.596870 -0.45   0.654
## groupL. sicilis.RoadSalt                   -0.502999  0.855778   0.571931 -0.59   0.557
## groupSkistodiaptomus.RoadSalt              -1.281873  0.854340   0.586252 -1.50   0.134
## est_chloride                               -0.001442  0.000578   0.000379 -2.49   0.013
## groupL. sicilis.MgCl2:est_chloride         -0.000391  0.000595   0.000424 -0.66   0.511
## groupSkistodiaptomus.MgCl2:est_chloride     0.001471  0.000638   0.000689  2.30   0.021
## groupL. minutus.NaCl:est_chloride           0.000646  0.000734   0.000433  0.88   0.379
## groupL. sicilis.NaCl:est_chloride           0.000714  0.000614   0.000403  1.16   0.245
## groupSkistodiaptomus.NaCl:est_chloride     -0.000898  0.000678   0.000421 -1.32   0.185
## groupL. sicilis.RoadSalt:est_chloride       0.000813  0.000571   0.000380  1.42   0.154
## groupSkistodiaptomus.RoadSalt:est_chloride  0.001076  0.000572   0.000382  1.88   0.060
## Log(scale)                                 -0.621551  0.094614   0.037266 -6.57 5.1e-11
## 
## Scale= 0.537 
## 
## Weibull distribution
## Loglik(model)= -3208   Loglik(intercept only)= -3680.4
##  Chisq= 944.8 on 15 degrees of freedom, p= 9e-192 
## (Loglikelihood assumes independent observations)
## Number of Newton-Raphson Iterations: 8 
## n= 1793
```

`survreg()` coefficients are on the log(time) scale; exponentiating
gives the multiplicative change in expected survival time (acceleration
factor) – values below 1 indicate shorter survival time.

``` r
knitr::kable(exp(coef(weibull_fit)), col.names = "Acceleration factor", digits = 3)
```

|                                            | Acceleration factor |
|:-------------------------------------------|--------------------:|
| (Intercept)                                |            1583.116 |
| groupL. sicilis.MgCl2                      |               4.857 |
| groupSkistodiaptomus.MgCl2                 |               0.210 |
| groupL. minutus.NaCl                       |               0.329 |
| groupL. sicilis.NaCl                       |               0.782 |
| groupSkistodiaptomus.NaCl                  |               0.622 |
| groupL. sicilis.RoadSalt                   |               0.605 |
| groupSkistodiaptomus.RoadSalt              |               0.278 |
| est_chloride                               |               0.999 |
| groupL. sicilis.MgCl2:est_chloride         |               1.000 |
| groupSkistodiaptomus.MgCl2:est_chloride    |               1.001 |
| groupL. minutus.NaCl:est_chloride          |               1.001 |
| groupL. sicilis.NaCl:est_chloride          |               1.001 |
| groupSkistodiaptomus.NaCl:est_chloride     |               0.999 |
| groupL. sicilis.RoadSalt:est_chloride      |               1.001 |
| groupSkistodiaptomus.RoadSalt:est_chloride |               1.001 |

### Predicted survivorship across the salinity gradient

Model-predicted survival curves (lines, by day) are overlaid on the
observed daily proportional survival (points). Predictions are
restricted per species x salt group to hours actually observed in that
group, so lines don’t extrapolate past the last check.

``` r
plot_days = daily_prop_data %>% 
  filter(day > 0) %>% 
  distinct(day) %>% 
  arrange(day) %>% 
  pull(day)

obs_hour_range = daily_prop_data %>% 
  group_by(species, salt) %>% 
  summarise(max_hour = max(hour), .groups = "drop")

group_map = surv_model_data %>% distinct(species, salt, group)

shape = 1 / weibull_fit$scale

pred_grid = obs_hour_range %>% 
  left_join(group_map, by = c("species", "salt")) %>% 
  tidyr::crossing(
    est_chloride = seq(0, max(surv_model_data$est_chloride, na.rm = TRUE), length.out = 100),
    day = plot_days
  ) %>% 
  mutate(hour = day * 24) %>% 
  filter(hour <= max_hour, hour > 0) %>% 
  select(-max_hour)

pred_grid = pred_grid %>% 
  mutate(
    lp = predict(weibull_fit, newdata = pred_grid, type = "lp"),
    surv_prob = 1 - pweibull(hour, shape = shape, scale = exp(lp))
  )

ggplot(pred_grid, aes(x = est_chloride, y = surv_prob, colour = factor(day))) + 
  facet_grid(salt ~ species, scales = "free_x") + 
  geom_hline(yintercept = 0.5, colour = "grey") + 
  geom_line(linewidth = 1.5) + 
  geom_point(
    data = daily_prop_data %>% filter(day %in% plot_days, day > 0, day < 6),
    aes(x = est_chloride, y = prop_surv, colour = factor(day)),
    alpha = 0.3
  ) + 
  labs(x = "Chloride-equivalent dose (mg/L)", y = "Survival probability", colour = "Day") + 
  theme_matt_facets()
```

<img src="../Figures/report/weibull-pred-plot-1.png" style="display: block; margin: auto;" />

Note: the model assumes a single shared Weibull shape parameter across
all species/salt/dose combinations (no `strata()` term). If the cloglog
diagnostic above shows clearly non-parallel lines across groups,
consider refitting with `strata(salt)` (or `strata(group)`) so each
group gets its own shape, and update the `shape` term above accordingly.

### LC50 Values

``` r

daily_prop_data %>% 
    filter(exp_day != 0) %>% 
  ggplot(aes(x = est_chloride, y = prop_surv, colour = factor(day), weight = initial)) + 
  facet_grid(species~salt, scales = "free") + 
  geom_hline(yintercept = 0.5) + 
  geom_point(aes(size = initial), alpha = 0.6)+ 
  geom_smooth(method = "glm",
              method.args = list(family = "quasibinomial"), 
              se = F, 
              linewidth = 2.5) + 
  scale_y_continuous(breaks = c(0,1)) +
  labs(x = "Estimated Chloride (mg)", 
       y = "Proportion Surviving", 
       size = "N", 
       colour = "Day") + 
  theme_matt_facets() + 
  theme(axis.text.x = element_text(angle = 310, hjust = 0, vjust = 0.5),
        strip.text.y.right = element_text(size = 15))
```

<img src="../Figures/report/prop-surv-plot-1.png" style="display: block; margin: auto;" />

We previously fit a separate logistic regression for each species x salt
x day subset and extracted the LC50 (chloride concentration producing
50% mortality) from each with `dose.p()`. That approach has two
problems: (1) each
`glm(prop_surv ~ est_chloride, family = quasibinomial)` ignored how many
individuals each proportion was based on (`initial` ranges from 3 to 12
per replicate), so a 3-animal dish counted as much as a 12-animal dish;
and (2) fitting each day in total isolation, with no shared information
across days, gave wildly unstable estimates on days with little
mortality spread (e.g. an LC50 of 4.2x10^16 g Cl for one group) and
discarded the standard errors before plotting, so there was no way to
see which day-specific estimates were trustworthy.

Instead, we fit one quasibinomial model per species x salt combination,
using the actual survival counts (`cbind(n_surviving, n_dead)`, which
supplies the sample size directly rather than via `weights`) and an
`est_chloride * day` interaction. This pools information across days
within a group and lets us formally test whether the dose-response
relationship (and hence LC50) changes over time, via an F-test comparing
the model with and without the interaction (appropriate here since
`quasibinomial` doesn’t have a well-defined likelihood for a chi-square
LRT).

``` r

salt_cols = c("MgCl2" = "#761968", 
              "NaCl" = "#32ad3a", 
              "RoadSalt" = "red")


lc50_data <- daily_prop_data %>%
  filter(day != 0, !is.na(n_surviving)) %>%
  mutate(n_dead   = initial - n_surviving,
         cl_g     = est_chloride / 1000,   # g/L
         exp_date = factor(exp_date),
         dish     = interaction(exp_date, sex, treatment, replicate, drop = TRUE)) %>%  # one level per dish
  # Centre dose and day within each species x salt group: uncentred, the intercept
  # sits far from the data and glmer can report false convergence failures
  group_by(species, salt) %>%
  mutate(cl_mean = mean(cl_g), day_mean = mean(day),
         cl_c  = cl_g - cl_mean,
         day_c = day - day_mean) %>%
  ungroup()

# Random intercepts for collection date (when there is more than one) and dish
fit_lc50 <- function(d, fixed) {
  re <- if (n_distinct(d$exp_date) > 1) "(1 | exp_date) + (1 | dish)" else "(1 | dish)"
  glmer(as.formula(paste("cbind(n_surviving, n_dead) ~", fixed, "+", re)),
        data = d, family = binomial,
        control = glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5)))
}

lc50_models <- lc50_data %>%
  group_by(species, salt) %>%
  nest() %>%
  mutate(model_full = map(data, ~ fit_lc50(.x, "cl_c * day_c")),
         model_red  = map(data, ~ fit_lc50(.x, "cl_c + day_c")),
         interaction_test = map2(model_red, model_full, ~ anova(.x, .y)))  # likelihood-ratio test

# Convergence and singularity messages for a fit, kept for the table
fit_notes <- function(m) {
  msg <- c(m@optinfo$conv$lme4$messages, if (isSingular(m)) "singular")
  paste(unique(msg), collapse = "; ")
}
```

``` r
interaction_summary <- lc50_models %>%
  mutate(n_dates    = map_int(data, ~ n_distinct(.x$exp_date)),
         chisq      = map_dbl(interaction_test, ~ .x$Chisq[2]),
         p_value    = map_dbl(interaction_test, ~ .x$`Pr(>Chisq)`[2]),
         notes_full = map_chr(model_full, fit_notes),
         notes_red  = map_chr(model_red, fit_notes)) %>%
  ungroup() %>%
  mutate(p_adj = p.adjust(p_value, method = "holm")) %>%
  dplyr::select(species, salt, n_dates, chisq, p_value, p_adj, notes_full, notes_red)

knitr::kable(interaction_summary, digits = 3,
             caption = "Likelihood-ratio test of the chloride:day interaction in each species x salt binomial GLMM (random intercepts for collection date and dish). p_adj: Holm correction across the 8 tests.")
```

| species | salt | n_dates | chisq | p_value | p_adj | notes_full | notes_red |
|:---|:---|---:|---:|---:|---:|:---|:---|
| L. sicilis | RoadSalt | 2 | 41.685 | 0.000 | 0.000 |  |  |
| Skistodiaptomus | RoadSalt | 1 | 1.363 | 0.243 | 0.972 |  |  |
| Skistodiaptomus | NaCl | 5 | 1.856 | 0.173 | 0.866 |  |  |
| Skistodiaptomus | MgCl2 | 2 | 0.607 | 0.436 | 1.000 |  |  |
| L. minutus | NaCl | 5 | 2.675 | 0.102 | 0.611 |  |  |
| L. sicilis | NaCl | 11 | 7.821 | 0.005 | 0.036 |  |  |
| L. minutus | MgCl2 | 3 | 0.163 | 0.686 | 1.000 |  |  |
| L. sicilis | MgCl2 | 7 | 0.336 | 0.562 | 1.000 | boundary (singular) fit: see help(‘isSingular’); singular | boundary (singular) fit: see help(‘isSingular’); singular |

Likelihood-ratio test of the chloride:day interaction in each species x
salt binomial GLMM (random intercepts for collection date and dish).
p_adj: Holm correction across the 8 tests.

Only `L. sicilis` x RoadSalt shows a significant chloride:day
interaction after correcting for multiple comparisons; the others are
suggestive at best (uncorrected p ~ 0.09 for `L. sicilis`/NaCl and
`Skistodiaptomus`/NaCl) or show no evidence of a time trend.

To visualize this, we convert each group’s fitted intercept/slope-by-day
into an LC50(day) trajectory with a delta-method confidence interval
(the same approach `dose.p()` uses for a single model, extended here to
a day-varying intercept and slope), evaluated only across the days
actually observed within each species x salt group.

``` r
# LC50(day) from the fixed effects, with a delta-method SE; centring is undone here
lc50_trajectory <- function(model, days, cl_mean, day_mean) {
  cf <- fixef(model); vc <- as.matrix(vcov(model))
  b0 <- cf[["(Intercept)"]]; b1 <- cf[["cl_c"]]
  b2 <- cf[["day_c"]];       b3 <- cf[["cl_c:day_c"]]
  map_dfr(days, function(d) {
    dc <- d - day_mean
    N <- -(b0 + b2 * dc); D <- b1 + b3 * dc
    grad <- c("(Intercept)" = -1 / D, "cl_c" = -N / D^2,
              "day_c" = -dc / D,      "cl_c:day_c" = -N * dc / D^2)[rownames(vc)]
    tibble(day = d, lc50_g = cl_mean + N / D,
           se = sqrt(as.numeric(t(grad) %*% vc %*% grad)))
  })
}

group_info <- lc50_data %>%
  group_by(species, salt) %>%
  summarise(min_day = min(day), max_day = max(day),
            cl_mean = first(cl_mean), day_mean = first(day_mean), .groups = "drop")

lc50_traj <- lc50_models %>%
  dplyr::select(species, salt, model_full) %>%
  left_join(group_info, by = c("species", "salt")) %>%
  mutate(traj = pmap(list(model_full, min_day, max_day, cl_mean, day_mean),
                     \(m, lo, hi, cm, dm) lc50_trajectory(m, seq(lo, hi, length.out = 30), cm, dm))) %>%
  dplyr::select(species, salt, traj) %>%
  unnest(traj) %>%
  ungroup() %>%
  mutate(lwr_g = pmax(lc50_g - 1.96 * se, 0),
         upr_g = lc50_g + 1.96 * se)
```

``` r

lc50_traj |>  
  filter(!(species == "Skistodiaptomus" & salt %in% c("MgCl2", "NaCl") | 
             species == "L. sicilis" & day > 5)) |> 
ggplot(aes(x = day, y = lc50_g, colour = salt, fill = salt)) + 
  facet_wrap(species ~ .) + 
  geom_ribbon(aes(ymin = lwr_g, ymax = upr_g), alpha = 0.2, colour = NA) + 
  geom_line(linewidth = 1.2) + 
  scale_color_manual(values = salt_cols) + 
  scale_fill_manual(values = salt_cols) + 
  coord_cartesian(ylim = c(0,15)) + 
  labs(x = "Day", y = "LC50 (g Chloride / L)") + 
  theme_matt_facets() 
```

<img src="../Figures/report/lc50-trajectory-plot-1.png" style="display: block; margin: auto;" />

The ribbon width makes the earlier instability visible rather than
hiding it: for example, the `L. sicilis`/NaCl and
`Skistodiaptomus`/MgCl2 trajectories carry very wide intervals at the
days where the interaction test above was non-significant, meaning those
day-to-day changes in LC50 shouldn’t be over-interpreted. The `RoadSalt`
trajectories (and `L. sicilis`/MgCl2) are comparatively well-identified
across the full day range.

## CTmax vs. predicted mortality

``` r
# Predicted mortality for each CTmax animal, from its species x salt LC50 GLMM
# (fixed effects only), at its chloride dose and exposure day. Exposure day is
# days from collection to the CTmax assay, capped to the days covered by the
# survival data for that group, so the model is never extrapolated.
ctmax_mort_data <- ctmax_data %>%
  filter(!is.na(cl_conc)) %>%
  left_join(group_info, by = c("species", "salt")) %>%
  mutate(exp_day = pmin(pmax(acc_time, min_day), max_day),
         cl_c    = cl_conc - cl_mean,      # same centring as the LC50 models
         day_c   = exp_day - day_mean) %>%
  group_by(species, salt) %>%
  nest() %>%
  left_join(lc50_models %>% dplyr::select(species, salt, model_full),
            by = c("species", "salt")) %>%
  mutate(data = map2(data, model_full, ~ mutate(.x,
           pred_mort = 1 - predict(.y, newdata = .x, re.form = NA, type = "response")))) %>%
  dplyr::select(-model_full) %>%
  unnest(data) %>%
  ungroup() %>%
  # Change in CTmax relative to the mean control on the same assay date. Controls
  # are spring water, so controls from either salt's assay that day are used.
  group_by(assay_date, species) %>%
  mutate(delta_ctmax = ctmax - mean(ctmax[dose_group == "Control"])) %>%
  ungroup() %>%
  mutate(group = interaction(species, salt, drop = TRUE))   # L. minutus has no road salt
```

``` r
# Species x salt is collapsed into one factor because L. minutus has no road salt
mort_full <- lmer(ctmax ~ pred_mort * group + (1 | assay_date),
                  data = ctmax_mort_data, REML = FALSE)                # a slope per species x salt
mort_same <- lmer(ctmax ~ group + pred_mort:species + (1 | assay_date),
                  data = ctmax_mort_data, REML = FALSE)                # salts share one slope per species

# LRT: one slope per species (salts share it) vs. a slope per salt
knitr::kable(anova(mort_same, mort_full), digits = 3,
             caption = "Likelihood-ratio test of whether the CTmax-mortality slope differs between salts within each species.")
```

|           | npar |      AIC |      BIC |    logLik | deviance | Chisq |  Df | Pr(\>Chisq) |
|:----------|-----:|---------:|---------:|----------:|---------:|------:|----:|------------:|
| mort_same |    9 | 2093.985 | 2128.834 | -1037.992 | 2075.985 |    NA |  NA |          NA |
| mort_full |   12 | 2097.506 | 2143.972 | -1036.753 | 2073.506 | 2.479 |   3 |       0.479 |

Likelihood-ratio test of whether the CTmax-mortality slope differs
between salts within each species.

``` r

mort_fit <- update(mort_full, REML = TRUE)
mort_slopes <- emmeans::emtrends(mort_fit, pairwise ~ group, var = "pred_mort", adjust = "holm")
knitr::kable(mort_slopes$emtrends, digits = 2,
             caption = "Change in CTmax (°C) per unit of predicted mortality (0 to 1) for each species x salt.")
```

| group               | pred_mort.trend |   SE |     df | lower.CL | upper.CL |
|:--------------------|----------------:|-----:|-------:|---------:|---------:|
| L. minutus.MgCl2    |           -1.10 | 4.48 | 340.41 |    -9.91 |     7.70 |
| L. sicilis.MgCl2    |          -12.58 | 2.31 | 333.54 |   -17.13 |    -8.04 |
| L. minutus.NaCl     |           -5.36 | 4.11 | 333.30 |   -13.44 |     2.71 |
| L. sicilis.NaCl     |          -10.48 | 1.60 | 285.24 |   -13.63 |    -7.32 |
| L. sicilis.RoadSalt |           -6.67 | 3.71 | 327.23 |   -13.97 |     0.63 |

Change in CTmax (°C) per unit of predicted mortality (0 to 1) for each
species x salt.

``` r
knitr::kable(mort_slopes$contrasts, digits = 3,
             caption = "Pairwise slope differences (Holm-adjusted).")
```

| contrast                               | estimate |    SE |      df | t.ratio | p.value |
|:---------------------------------------|---------:|------:|--------:|--------:|--------:|
| L. minutus.MgCl2 - L. sicilis.MgCl2    |   11.481 | 5.038 | 339.200 |   2.279 |   0.233 |
| L. minutus.MgCl2 - L. minutus.NaCl     |    4.261 | 6.056 | 339.010 |   0.704 |   1.000 |
| L. minutus.MgCl2 - L. sicilis.NaCl     |    9.376 | 4.755 | 344.057 |   1.972 |   0.445 |
| L. minutus.MgCl2 - L. sicilis.RoadSalt |    5.569 | 5.815 | 335.973 |   0.958 |   1.000 |
| L. sicilis.MgCl2 - L. minutus.NaCl     |   -7.220 | 4.711 | 333.362 |  -1.532 |   1.000 |
| L. sicilis.MgCl2 - L. sicilis.NaCl     |   -2.105 | 2.792 | 344.396 |  -0.754 |   1.000 |
| L. sicilis.MgCl2 - L. sicilis.RoadSalt |   -5.912 | 4.372 | 329.113 |  -1.352 |   1.000 |
| L. minutus.NaCl - L. sicilis.NaCl      |    5.115 | 4.407 | 341.307 |   1.160 |   1.000 |
| L. minutus.NaCl - L. sicilis.RoadSalt  |    1.308 | 5.535 | 330.706 |   0.236 |   1.000 |
| L. sicilis.NaCl - L. sicilis.RoadSalt  |   -3.807 | 4.043 | 339.513 |  -0.942 |   1.000 |

Pairwise slope differences (Holm-adjusted).

``` r
ggplot(ctmax_mort_data, aes(x = pred_mort, y = delta_ctmax, colour = salt, fill = salt)) +
  facet_wrap(~ species) +
  geom_hline(yintercept = 0, colour = "grey60") +
  geom_point(alpha = 0.5, size = 1.5, position = position_jitter(width = 0.01, height = 0)) +
  geom_smooth(method = "lm", formula = y ~ x, alpha = 0.2) +
  scale_colour_manual(values = salt_cols) +
  scale_fill_manual(values = salt_cols) +
  labs(x = "Predicted mortality at the animal's dose",
       y = "Change in CTmax vs.\nsame-day controls (°C)",
       colour = "Salt", fill = "Salt") +
  theme_matt_facets()
```

<img src="../Figures/report/ctmax-mortality-plot-1.png" style="display: block; margin: auto;" />

## Body Sizes

``` r

size_data %>% 
  filter(species != "Other") %>% 
ggplot(aes(x = size)) + 
  facet_wrap(species~.) + 
  geom_histogram(fill = "grey", colour = "grey30",
                 binwidth = 0.05) + 
  labs(x = "Body Size (mm)") + 
  theme_matt_facets()
```

<img src="../Figures/report/size-plot-1.png" style="display: block; margin: auto;" />
