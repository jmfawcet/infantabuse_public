
# Priors ------------------------------------------------------------------

plot_limits = c(0,40)
plot_labs_at = seq(0, 40, 5)

mm_priors = c(
  prior(logistic(-2, .75), class='Intercept'),
  prior(normal(0, .5), class='sd')
)

# Run Basic Model ------------------------------------------------------------

mm1 = brm(X|trials(n) ~ 1 + (1 | eid) + (1 | study), backend='cmdstanr',
          data=mm_dat, cores=8, iter=10000, chains=8, 
          family=binomial, threads = threading(2),
          file = 'models/mm1', file_refit = 'on_change',
          prior = mm_priors, control=list(adapt_delta=.99, max_treedepth=18))

# Estimate without Regalado
mm1_noreg = brm(X|trials(n) ~ 1 + (1 | eid) + (1 | study), backend='cmdstanr',
          data=mm_dat %>% filter(pabuse < 20), cores=8, iter=10000, chains=8, 
          family=binomial, threads = threading(2),
          file = 'models/mm1_noreg', file_refit = 'on_change',
          prior = mm_priors, control=list(adapt_delta=.99, max_treedepth=18))

# Plot --------------------------------------------------------------------

study_post = posterior_epred(mm1, 
                             newdata = data.frame(n = 1, study=unique(mm_dat$study)), 
                             transform = TRUE, re_formula=~(1 | study)) %>%
  apply(2, hdi_interval) %>%
  t() %>%
  data.frame() %>%
  mutate_if(is.numeric, function(x) {x*100}) %>%
  mutate(study=unique(mm_dat$study)) %>%
  right_join(select(mm_dat, study, eid, pabuse)) %>%
  mutate(pi_lb = NA, pi_ub = NA, sort=med, obs=pabuse) %>%
  mutate_if(is.numeric, round, 1)

overall_post = posterior_epred(mm1, newdata = data.frame(n = 1), transform = TRUE, re_formula=NA) %>%
  apply(2, hdi_interval) %>%
  t() %>%
  data.frame() %>%
  mutate_if(is.numeric, function(x) {x*100}) %>%
  round(1)

set.seed(97865122)
overall_pi = posterior_epred(mm1, 
                             newdata = data.frame(n = 1, study=9999), 
                             transform = TRUE, allow_new_levels=TRUE, re_formula=~(1 | study)) %>%
  apply(2, hdi_interval) %>%
  t() %>%
  data.frame() %>%
  mutate_if(is.numeric, function(x) {x*100}) %>%
  round(1)

mm_plot_dat = mm_dat %>%
  select(study, eid, n, Forest_Plot_Caption) %>%
  left_join(study_post, by=c('study', 'eid')) %>%
  rename(c_m = med) %>%
  bind_rows(data.frame(
    study='Overall', n=mean(mm_dat$n), nabuse=NA, pabuse=NA, 
    country=NA, c_m=overall_post$med, lb=overall_post$lb, ub=overall_post$ub,
    obs=NA, pi_lb=overall_pi$lb, pi_ub=overall_pi$ub, sort=999)) %>%
  arrange(sort) %>%
  mutate(study2 = fct_reorder(study, sort, mean, .desc=TRUE), 
         Forest_Plot_Caption=ifelse(is.na(Forest_Plot_Caption), 'Overall', Forest_Plot_Caption),
         Forest_Plot_Caption=fct_reorder(Forest_Plot_Caption, sort, mean, .desc=TRUE))

# Plot --------------------------------------------------------------------

# Set APA theme
apatheme=theme_bw()+
  theme(panel.grid.major=element_blank(),
        panel.grid.minor=element_blank(),
        #panel.spacing.x = unit(0,"line"),
        axis.line=element_line(),
        text=element_text(family='sans'),
        strip.text.x = element_text(size = 9),
        strip.text.y = element_text(size = 7),
        legend.position='none')

plot_custom_colors <- c(
  'GoldenDream' = "#EBCC2A",
  'BostonBlue'  = "#3B9AB2",
  'Red' = '#F21A00',
  'Black'       = "#000000")

# Forest Plot -------------------------------------------------------------

mm_plot1 = ggplot(mm_plot_dat, aes(y=Forest_Plot_Caption, x=c_m, xmin=lb, xmax=ub))+
  # Add CI bars
  geom_errorbarh(height=0, lwd=.55) +
  geom_errorbarh(data=subset(mm_plot_dat, study2=='Overall'), height=0, lwd=.2, mapping=aes(xmin=pi_lb, xmax=pi_ub)) +
  geom_vline(xintercept=0, color='black', linetype='dashed') +
  # Add data points and color-code them; set point size based on the sample size of the study
  geom_point(data=subset(mm_plot_dat, study2!='Overall'), color='black', fill='black', shape=21, aes(size=n))+
  geom_point(data=subset(mm_plot_dat, study2=='Overall'), color='black', fill='black', shape=22, aes(size=n))+
  # Specify the limits of the x-axis and relabel it
  scale_x_continuous(limits=figure_end_points, name='Prevalence of Reported Abuse (%)', breaks=figure_expanse) +
  geom_point(data=mm_plot_dat, x=mm_plot_dat$obs, pch=4, size=2)+
  # Give y-axis a meaningful label
  ylab('')+
  scale_size(range=c(1, 4)) + 
  apatheme +
  theme(
    panel.background = element_rect(fill='transparent'), #transparent panel bg
    plot.background = element_rect(fill='transparent', color=NA), #transparent plot bg
    panel.grid.major = element_blank(), #remove major gridlines
    panel.grid.minor = element_blank(), #remove minor gridlines
    legend.background = element_rect(fill='transparent'), #transparent legend bg
    legend.box.background = element_rect(fill='transparent'),
    plot.title = element_text(hjust = 0.5, size = 14, face = "bold")) + 
  ggtitle("Any Abuse")


plot(mm_plot1)
ggsave(mm_plot1, file='figures/mm_fig.pdf', width=5, height=3, bg='transparent')
ggsave(mm_plot1, file='figures/mm_fig.png', width=5, height=3, bg='transparent')
