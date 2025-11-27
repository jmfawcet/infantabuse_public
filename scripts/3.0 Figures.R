final_plot = mm_plot1 + 
  g1_shaking  +
  spanking_plot1 + 
  smothering_plot1 +
  hitting_plot1 +
  slapping_plot1 +
  plot_layout(ncol = 2, nrow = 3)

# Display the final plot
print(final_plot)
ggsave('figures/final_plot.pdf', final_plot, width=10, height=9)
