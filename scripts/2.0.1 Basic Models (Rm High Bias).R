
# Priors ------------------------------------------------------------------

plot_limits = c(0,40)
plot_labs_at = seq(0, 40, 5)

mm_priors = c(
  prior(logistic(-2, .75), class='Intercept'),
  prior(normal(0, .5), class='sd')
)

# Run Basic Model w/o High Bias ------------------------------------------------------------

mm1_nohigh = brm(X|trials(n) ~ 1 + (1 | eid) + (1 | study), backend='cmdstanr',
          data=mm_dat_noHigh, cores=8, chains=8, iter=10000, family=binomial, threads = threading(2),
          file = 'models/mm1_nohigh', file_refit = 'on_change',
          prior = mm_priors, control=list(adapt_delta=.99, max_treedepth=18))

# Estimate without Regalado
mm1_noreg_nohigh = brm(X|trials(n) ~ 1 + (1 | eid) + (1 | study), backend='cmdstanr',
          data=mm_dat_noHigh %>% filter(pabuse < 20), cores=8, chains=8, iter=10000, 
          family=binomial, threads = threading(2),
          file = 'models/mm1_noreg_nohigh', file_refit = 'on_change',
          prior = mm_priors, control=list(adapt_delta=.99, max_treedepth=18))

# Post and PI
overall_post = posterior_epred(mm1_nohigh, newdata = data.frame(n = 1), transform = TRUE, re_formula=NA) %>%
  apply(2, hdi_interval) %>%
  t() %>%
  data.frame() %>%
  mutate_if(is.numeric, function(x) {x*100}) %>%
  round(1)

set.seed(97865122)
overall_pi = posterior_epred(mm1_nohigh, 
                             newdata = data.frame(n = 1, study=9999), 
                             transform = TRUE, allow_new_levels=TRUE, re_formula=~(1 | study)) %>%
  apply(2, hdi_interval) %>%
  t() %>%
  data.frame() %>%
  mutate_if(is.numeric, function(x) {x*100}) %>%
  round(1)

