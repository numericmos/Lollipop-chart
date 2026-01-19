# Lollipop-chart
library(ggplot2)
library(scales)

# Summarize total bytes per destination IP
destination_summary <- aggregate(
  bytes_transferred ~ destination_ip,
  data = traffic_data,
  FUN = sum
)

# Sort in descending order
destination_summary <- destination_summary[order(
  destination_summary$bytes_transferred,
  decreasing = TRUE
), ]

# Select top 10 destinations
top_destinations <- head(destination_summary, 10)

# Plot (Lollipop Chart)
ggplot(top_destinations,
       aes(x = bytes_transferred,
           y = reorder(destination_ip, bytes_transferred))) +

  # Grey line segments from 0 to bytes value
  geom_segment(aes(
    x = 0,
    xend = bytes_transferred,
    y = reorder(destination_ip, bytes_transferred),
    yend = reorder(destination_ip, bytes_transferred)
  ),
  color = "grey70") +

  # Green gradient points
  geom_point(aes(color = bytes_transferred), size = 4) +
  scale_color_gradient(low = "lightgreen", high = "darkgreen") +

  # Labels, titles
  labs(
    title = "Top 10 Network Destinations by Bytes Transferred",
    x = "Bytes Transferred",
    y = "Destination IP Address"
  ) +

  # Display numeric values at the end of lines
  geom_text(aes(
    label = comma(bytes_transferred),
    x = bytes_transferred
  ),
  hjust = -0.1,
  size = 3.5) +

  # Theme adjustments
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, size = 16, face = "bold"),
    axis.title.x = element_text(size = 12, face = "bold"),
    axis.title.y = element_text(size = 12, face = "bold"),
    axis.text.y = element_text(size = 10),
    legend.position = "none"
  ) +
  # Expand right margin so labels are visible
  scale_x_continuous(expand = expansion(mult = c(0, 0.15)))
