# Setup -------------------------------------------------------------------

## Set working directory
setwd("../Replication")

## Load example data
load(file = "data/example_data.RData")

## Set alpha level for hypothesis testing
alpha <- 0.05

# Analysis ----------------------------------------------------------------

## Total number of experimental units, treated units and control units
N <- nrow(example_data)
n_1 <- sum(example_data$z)
n_0 <- N - n_1

## Estimate Difference-in-Means
est_diff_in_Means <- mean(example_data$y[example_data$z == 1]) -
  mean(example_data$y[example_data$z == 0])
round(x = est_diff_in_Means, digits = 2)

## Conservatively estimate variance of Difference-in-Means
est_var_diff_in_means <- var(example_data$y[example_data$z == 1]) / n_1 + 
  var(example_data$y[example_data$z == 0]) / n_0
round(x = sqrt(est_var_diff_in_means), digits = 2)

## Construct two-sided (1 - alpha)100 percent confidence interval
CI <- c(est_diff_in_Means - qnorm(p = 1 - alpha/2) * sqrt(est_var_diff_in_means),
        est_diff_in_Means + qnorm(p = 1 - alpha/2) * sqrt(est_var_diff_in_means))
round(x = CI, digits = 2)

## Lower bound of proportion of Always-Openers given observed data
lb_prop_AOs <- sum(example_data$y) / N

## Feasible space of proportion of Always-Openers
prop_AOs <- seq(from = lb_prop_AOs, to = 1, by = 1/N)
round(x = min(prop_AOs), digits = 2)

## Lower bounds of (1 - alpha)100 percent CIs over feasible space of proportion of Always-Openers
CI_lbs <- sapply(X = prop_AOs,
                 FUN = function(x) { (1/x) * (est_diff_in_Means - qnorm(p = 1 - alpha/2) * sqrt(est_var_diff_in_means)) })

## Lower bounds of (1 - alpha)100 percent CIs over feasible space of proportion of Always-Openers
CI_ubs <- sapply(X = prop_AOs,
                 FUN = function(x) { (1/x) * (est_diff_in_Means + qnorm(p = 1 - alpha/2) * sqrt(est_var_diff_in_means)) })


# Figure ------------------------------------------------------------------

## Create data for Figure 2
plot_data <- data.frame(prop_AOs = prop_AOs,
                        bound = c(CI_lbs, CI_ubs),
                        type = c(rep(x = "Lower", times = length(CI_lbs)),
                                 rep(x = "Upper", times = length(CI_ubs))))
library(ggplot2)
library(dplyr)
CI_plot <- ggplot(data = plot_data, mapping = aes(x = prop_AOs,
                                                  y = bound)) +
  scale_y_continuous(limits = c(-0.15, 0.0125)) +
  scale_x_continuous(breaks = seq(from = 0.6, to = 1, by = 0.1)) +
  geom_line(data = filter(.data = plot_data,
                          type == "Lower")) +
  geom_line(data = filter(.data = plot_data,
                          type == "Upper")) +
  theme_bw() +
  labs(x = "Proportion of Always-Openers",
       y = "ATE among Always-Openers") +
  geom_hline(yintercept = 0,
             linetype = "dashed",
             color = "gray")
CI_plot
ggsave(plot = CI_plot,
       file = "code_and_output//CI_plot.pdf",
       width = 6,
       height = 4,
       units = "in",
       dpi = 600)