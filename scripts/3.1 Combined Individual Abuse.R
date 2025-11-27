
# Priors ------------------------------------------------------------------

comb_priors = c(
  prior(logistic(-2, .75), class='b'),
  prior(normal(0, .5), class='sd')
)

# Combine Data ------------------------------------------------------------

comb_dat = shaking_dat %>% mutate(type='shaking') %>%
  bind_rows(
    spanking_dat %>% mutate(type='spanking')
  ) %>%
  bind_rows(
    smothering_dat %>% mutate(type='smothering')
  ) %>%
  bind_rows(
    hit_dat %>% mutate(type='hitting')
  ) %>%
  bind_rows(
    slapping_dat %>% mutate(type='slapping')
  )

# Run Combined Model ------------------------------------------------------------

# This model was created specifically to permit comparison across
# categories of abuse. It uses a slightly different parameterization,
# so the output is a bit different but not by much.

comb1 = brm(X|trials(n) ~ type-1 + (type-1 | eid) + (type-1 | study), backend='cmdstanr',
               data=comb_dat, cores=8, chains=8, iter=10000, family=binomial, threads = threading(2),
               file = 'models/combined1', file_refit = 'on_change',
               prior = comb_priors, control=list(adapt_delta=.99, max_treedepth=18))

# Produces estimates comparable to those in the figures
rg = emmeans(comb1, ~type)
rg_resp = regrid(rg, transform = "response") 

#
# Difference in proportions
#

# "target vs mean of others" weights
lv = levels(rg_resp)$type
w  = rep(-1/(length(lv) - 1), length(lv)); names(w) = lv
w["spanking"] = 1

# Difference on the response scale (probability difference)
contrast(rg_resp, list(spanking_minus_others = w))

#
# Risk Ratio
#

# Define the two linear functions (weights must be named by the levels)
lv <- levels(rg_resp)$type
w_spank  = setNames(rep(0, length(lv)), lv); w_spank["spanking"] = 1
w_others = setNames(rep(1/(length(lv)-1), length(lv)), lv); w_others["spanking"] = 0

g2 = contrast(rg_resp, list(spanking = w_spank, others = w_others), name = "group")
g2_log = regrid(g2, transform = "log")

RR = pairs(g2_log)                    # log(p_spanking) - log(p_others)
summary(RR, type = "response")         # exp(...) = p_spanking / p_others


#
# Sanity check, do the same thing a different way to ensure
# we get roughly the same outcome; note here the CI approach
# differs and hypothesis reports mean rather than median
# by default. 
#

hypothesis(comb1, "
  100 * (
    inv_logit_scaled(typespanking)
    - 0.25 * (
        inv_logit_scaled(typehitting)
      + inv_logit_scaled(typeshaking)
      + inv_logit_scaled(typeslapping)
      + inv_logit_scaled(typesmothering)
    )
  ) = 0
")

hypothesis(comb1, "
    inv_logit_scaled(typespanking)
    / (0.25 * (
        inv_logit_scaled(typehitting)
      + inv_logit_scaled(typeshaking)
      + inv_logit_scaled(typeslapping)
      + inv_logit_scaled(typesmothering)
  )) = 0
")

