################################################################################
# Forest plot of the final multivariable logistic regression model
#
# Description:
#   Forest plot displaying odds ratios (ORs) and 95% confidence intervals
#   for factors associated with dental caries.
#
# Author: Juan Pablo Aguilar Ticona
################################################################################


#===============================================================================
# 1. Load packages
#===============================================================================

library(ggplot2)
library(dplyr)


#===============================================================================
# 2. Create dataset
#===============================================================================

forest_data <- data.frame(
  Variable = c(
    "Age (years)",
    "Use of toothpaste",
    "  <5 times/week",
    "  >5 times/week",
    "Consumption of salty snacks",
    "  Never",
    "  1–4 times/week",
    "  ≥5 times/week",
    "Caregiver's occupation",
    "  Employed",
    "  Unemployed"
  ),
  
  OR = c(
    1.20,
    NA, NA, 0.43,
    NA, NA, 0.45, 1.11,
    NA, NA, 0.40
  ),
  
  lower = c(
    0.94,
    NA, NA, 0.20,
    NA, NA, 0.15, 0.32,
    NA, NA, 0.16
  ),
  
  upper = c(
    1.55,
    NA, NA, 0.91,
    NA, NA, 1.22, 3.70,
    NA, NA, 0.94
  )
)


#===============================================================================
# 3. Prepare labels
#===============================================================================

forest_data$Variable <- factor(
  forest_data$Variable,
  levels = rev(forest_data$Variable)
)

forest_data$label <- ifelse(
  is.na(forest_data$OR),
  "",
  sprintf("%.2f (%.2f–%.2f)",
          forest_data$OR,
          forest_data$lower,
          forest_data$upper)
)


#===============================================================================
# 4. Forest plot
#===============================================================================

forest_plot <-
  ggplot(forest_data,
         aes(x = OR, y = Variable)) +
  
  ## Reference line
  geom_vline(
    xintercept = 1,
    linetype = "dashed",
    colour = "grey40"
  ) +
  
  ## Confidence intervals
  geom_errorbarh(
    aes(xmin = lower, xmax = upper),
    height = 0.20,
    linewidth = 0.8,
    colour = "#2C7FB8",
    na.rm = TRUE
  ) +
  
  ## Point estimates
  geom_point(
    size = 3,
    colour = "#2C7FB8",
    na.rm = TRUE
  ) +
  
  ## OR labels
  geom_text(
    aes(label = label),
    vjust = -0.8,
    size = 3,
    na.rm = TRUE
  ) +
  
  ## Log scale
  scale_x_log10() +
  
  ## Labels
  labs(
    x = "Odds ratio (log scale)",
    y = NULL,
    title = "Factors associated with dental caries"
  ) +
  
  ## Theme
  theme_minimal(base_size = 12) +
  theme(
    panel.grid.minor = element_blank(),
    axis.title.y = element_blank(),
    plot.title = element_text(face = "bold", hjust = 0.5)
  )


#===============================================================================
# 5. Display figure
#===============================================================================

forest_plot


#===============================================================================
# 6. Save figure
#===============================================================================

ggsave(
  filename = "Figures/Figure_forest_plot_caries.png",
  plot = forest_plot,
  width = 7,
  height = 5,
  dpi = 600
)