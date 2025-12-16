# Load necessary libraries
library(ggplot2)
library(tidyr)
library(dplyr)
library(patchwork) # For combining plots

# 1. Dataset Generation
set.seed(42)
sampling_data <- data.frame(
  subgroup = c("Urban-High", "Urban-Low", "Rural-High", "Rural-Low", "Remote"),
  bias = c(0.12, 0.08, 0.25, 0.18, 0.30),      # Expected sampling bias
  cost = c(40, 35, 80, 70, 150),              # Cost per unit ($)
  time = c(15, 10, 45, 30, 90),               # Time per unit (mins)
  pop_weight = c(0.35, 0.25, 0.15, 0.15, 0.10) # Population proportion
)

# 2. Optimization Formula
# Allocation is proportional to (Weight * Bias) / (Cost * Time) factor
sampling_data <- sampling_data %>%
  mutate(efficiency_factor = (pop_weight * bias) / sqrt(cost + time)) %>%
  mutate(n_allocated = round((efficiency_factor / sum(efficiency_factor)) * 2000))

# 3. Visualization A: The Allocation vs. Cost Trade-off
p1 <- ggplot(sampling_data, aes(x = n_allocated, y = cost, size = bias, color = subgroup)) +
  geom_point(alpha = 0.7) +
  geom_text(aes(label = subgroup), vjust = 2, size = 3) +
  scale_size_continuous(range = c(5, 15)) +
  labs(title = "Allocation Trade-off",
       subtitle = "Size indicates Bias; X-axis is allocated Sample Size",
       x = "Allocated Sample Size (n)", y = "Cost per Unit ($)") +
  theme_minimal() + theme(legend.position = "none")

# 4. Visualization B: Cost vs. Time Heatmap
p2 <- ggplot(sampling_data, aes(x = subgroup, y = n_allocated, fill = time)) +
  geom_bar(stat = "identity") +
  scale_fill_gradient(low = "skyblue", high = "darkblue") +
  labs(title = "Resource Pressure",
       subtitle = "Fill color indicates survey time per unit",
       x = "Subgroup", y = "Total Sample Allocated") +
  theme_minimal()

# Combine plots
final_dashboard <- p1 / p2
print(final_dashboard)