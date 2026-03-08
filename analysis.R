library(tidyverse)
library(here)
library(brms)
library(tidybayes)
library(bayesplot)
library(priorsense)
library(modelbased)

theme_set(theme_bw())

# load in data.

qb2 <- read_rds(here('data', 'session_1.rds'))

model_formula <- F1_lob2 ~ age * gender + stopword + school_type + art_rate +
  (1|school) + (1|part_id) + (1|word_id) + (1|following)

# Have a look at the default priors.
get_prior(model_formula, data=qb2)

# Here's the prior from the slides.
first_prior <- c(
  prior(student_t(3, 0, 2), class = "Intercept"),
  prior(normal(0, 2), class = "sigma"),
  prior(normal(0, 0.5), class = "b"),
  prior(normal(0, 2), coef = "art_rate"),
  prior(normal(0, 2), class = "b", coef = "stopwordTRUE"),
  prior(normal(0, 1), class = "sd"),
  prior(normal(0, 2), class = "sd", group = "following"),
  prior(normal(0, 2), class = "sd", group = "word_id")
)

# Model fit
trap_fit_1 <- brm(
  model_formula,  
  data = qb2,
  prior = first_prior,
  cores = 4,
  threads = 2,
  chains = 4,
  iter = 3000
)
## Optional exercise (I mean, they're all optional...): do a prior predictive
# check by using ('sample_prior = "only"'). 

# Have a look at the default plots.
plot(trap_fit_1)

# We can again use `modelbased` to look at the posterior.


f1_means <- estimate_means(
  trap_fit_1, by = c("age", "gender", "school_type"),
  backend = "emmeans",
  ci = 0.9
)

f1_means |> 
  ggplot(
    aes(
      x = age,
      y = Mean,
      ymin = CI_low,
      ymax = CI_high,
      colour = school_type
    )
  ) +
  geom_errorbar(position=position_dodge(width=0.6)) +
  geom_point(position=position_dodge(width=0.6)) +
  scale_y_reverse() +
  facet_grid(cols = vars(gender))
# Exercise which will take a while: try to get a model to fit with
# 'school_type' interactions.

school_type_means <- estimate_means(
  trap_fit_1, by = c("school_type"), 
  backend = "emmeans",
  ci = 0.9 # You might want to try a different ci width.
)

school_type_means |> 
  ggplot(
    aes(
      x = school_type,
      y = Mean,
      ymin = CI_low,
      ymax = CI_high,
    )
  ) +
  geom_errorbar(position=position_dodge(width=0.6)) +
  geom_point(position=position_dodge(width=0.6)) +
  scale_y_reverse()

# Note that a measure of _distance_ is more reliable for deciding if there's
# a real effect (more reliable than looking at two point-intervals (as in the 
# previous plot)).
trap_fit_1 |> 
  tidybayes::spread_draws(b_school_typePublic) |> 
  ggplot(
    aes(
      y = b_school_typePublic
    )
  ) +
  stat_eye(.width=c(0.5, 0.9)) +
  scale_y_reverse()
# How plausible is it that the difference in trap realisation between public and
# private schools is less than 0 (i.e., how plausible is it that trap is higher
# in the vowel space for speakers who went to public schools)? First estimate
# this visually, using the plot above. Second, we can estimate a percentage of
# samples in which it is greater than 0 as follows:
school_type_samples <- trap_fit_1 |> 
  tidybayes::spread_draws(b_school_typePublic) |> 
  pull(b_school_typePublic)
(length(school_type_samples[school_type_samples<0])/
  length(school_type_samples)) * 100

# Here are some traceplot options from the bayesplot package.

mcmc_trace(
  trap_fit_1,
  pars = vars(b_stopwordTRUE) # Exercise: produce a plot of the traceplot for
  # another variable.
)

mcmc_trace(
  trap_fit_1,
  regex_pars = "^b_"
)

mcmc_rank_overlay(
  trap_fit_1,
  regex_pars = "^b_"
)

# These plot rank ordered values for each chain to try to make something a bit
# visually easier: the idea is that one should not be higher or lower than 
# the others systematically for any length of time.
mcmc_rank_overlay(
    trap_fit_1,
    regex_pars = "^b_"
  ) +
  scale_colour_brewer(palette = "Dark2") +
  coord_cartesian(ylim=c(75,125))

# Exercise: use the `pp_check()` function to do a posterior predictive check.
# (you'd often do this while checking convergence).
 
# Let's make our fit worse!
qb2 <- qb2 |> 
  mutate(
    shmarticulation_rate = art_rate + rnorm(n=nrow(qb2), 0 , 0.1)
  )

bad_model_formula <- F1_lob2 ~ age * gender + stopword + school_type + art_rate + 
  shmarticulation_rate +
  (1|school) + (1|part_id) + (1|word_id) + (1|following)

trap_fit_nasty <- brm(
  bad_model_formula,  
  data = qb2,
  prior = first_prior,
  cores = 4,
  threads = 2,
  chains = 4,
  iter = 200,
  control = list(adapt_delta = 0.5)
)

# Try with just collinearity
trap_fit_less_nasty <- brm(
    bad_model_formula,  
    data = qb2,
    prior = first_prior,
    cores = 4,
    threads = 2,
    chains = 4,
    iter = 3000
)
# Note that the collinearity in articulation rate and shmarticulation rate
# is particularly bad for the intercept value. 
# This raises the quesiton of scaling. We really ought to be scaling
# both of these variables anyway to aid in model interpretation. 
# See what happens for this problem if we scale articulation rate and 
# shmarticulation rate?

# Bonus: let's look at random intercepts (no commentary given):
school_re <- trap_fit_1 |> 
  spread_draws(
    `^r_school.*`, regex = TRUE
  )

school_re |> 
  ggplot(
    aes(
      x = `r_school[Avonside.Girls'.High.School,Intercept]`
    )
  ) +
  geom_density()

school_re <- school_re |>
  mutate(
    a_sm_diff = `r_school[Avonside.Girls'.High.School,Intercept]` - 
      `r_school[St.Margaret's.College,Intercept]`
  ) 

school_re |> 
  ggplot(
    aes(
      x = a_sm_diff
    )
  ) +
  geom_density()

mean_qi(school_re$a_sm_diff, .width=0.9)

re_summaries <- trap_fit_1 |> 
  gather_draws(
    `^r_school.*`, regex = TRUE
  ) |> 
  mutate(
    # tidy names
   .variable = str_extract(
      .variable, 
      "r_school\\[([A-Za-z\\.']*)", 
      group = 1
    ) |> 
    str_replace_all("\\.", " ")
  ) |> 
  mean_qi(.width=.5)

re_summaries |> 
  ggplot(
    aes(
      y = reorder(.variable, .value),
      x = .value,
      xmin = .lower,
      xmax = .upper
    )
  ) +
  geom_vline(xintercept = 0, linetype = "dashed", linewidth = 0.5) +
  geom_errorbar() +
  geom_point() 
# AGS is actually an outlier here. Otherwise, no obvious rhyme or reason. 
# What's the width of these bars?
