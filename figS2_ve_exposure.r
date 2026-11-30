# Load necessary library for plotting
library(ggplot2)

# Define the function to calculate VE given k exposures
calculate_VE <- function(p0, VE_one, k) {
  # Calculate p1 based on VE for one exposure
  p1 <- (1 - VE_one) * p0
  
  # VE formula for multiple exposures
  VE_k <- 1 - (1 - (1 - p1)^k) / (1 - (1 - p0)^k)
  return(VE_k)
}

# Define the range of exposures (k)
k_values <- 1:50  # Number of exposures from 1 to 50

# Define multiple p0 values
p0_values <- c(0.2, 0.4, 0.6, 0.8)  # Different p0 values

# Define multiple VE_one values (vaccine effectiveness for one exposure)
VE_one_values <- c(0.2, 0.4, 0.6, 0.8)

# Create an empty data frame to store results
data <- data.frame()

# Loop over VE_one and p0 values to calculate VE for each k
for (VE_one in VE_one_values) {
  for (p0 in p0_values) {
    VE_values <- sapply(k_values, function(k) calculate_VE(p0, VE_one, k))
    temp_data <- data.frame(
      Exposures = k_values,
      VE = VE_values,
      p0 = as.factor(p0),  # Treat p0 as a categorical variable for plotting
      VE_one = paste("VE (1 exposure) =", VE_one)  # Label for each panel
    )
    data <- rbind(data, temp_data)  # Combine data for all VE_one and p0 values
  }
}

# Plot the relationship between VE and number of exposures for different p0 values
pdf('ve_vs_k.pdf',width = 11,height = 8)
ggplot(data, aes(x = Exposures, y = VE, color = p0, group = p0)) +
  geom_line(size = 1.1) +
  labs(
    #title = "Vaccine Effectiveness (VE) vs. Number of Exposures",
    #subtitle = "Panels Represent Different VE for 1 Exposure, Each With Its Own Y-Axis",
    x = "Number of Exposures (k)",
    y = "Vaccine Effectiveness (VE)",
    color = "p0"
  ) +
  facet_wrap(~ VE_one, ncol = 2, scales = "free_y") +  # Allow each panel to have its own y-axis
  theme_bw() +
  theme(
    text = element_text(size = 14),
    plot.title = element_text(hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5)
  )
dev.off()
