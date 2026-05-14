
# Data exploration
# Ordered list of cities by total amount of sales.

library(ggplot2)
library(dplyr)

pt_sales_final_city <- pt_sales_final %>%
  arrange(desc(total)) %>%
  mutate(city_name = factor(city_name, levels=city_name))

ggplot(pt_sales_final_city, aes(x = factor(city_name), y = total)) +
  geom_col(fill = "steelblue") +
  labs(
    x = "City",
    y = "Sales",
    title = "Total Sales by City"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, size = 14),
    axis.text.y = element_text(size = 14)
  )

# Total sales amount for each product by city

ggplot(pt_sales_product, aes(x = factor(product_id),
                             y = total,
                             fill = factor(city_id))) +
  geom_col(position = "dodge") +
  labs(
    x = "Product",
    y = "Amount",
    fill = "City",
    title = "Products by City"
  ) +
  theme_minimal()

# Rating average for the previous ordered list of cities

pt_sales_final_rating <- pt_sales_final %>%
  arrange(desc(total)) %>%
  mutate(city_name = factor(city_name, levels=city_name))

ggplot(pt_sales_final_rating, aes(x = factor(city_name), y = rating)) +
  geom_col(fill = "steelblue") +
  labs(
    x = "City",
    y = "Rating",
    title = "Rating by City"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, size = 14),
    axis.text.y = element_text(size = 14)
  )

# Population percentage involved in sales by city

library(tidyr)

pt_sales_final_plot <- pt_sales_final %>%
  mutate(prop_total = total / population, prop_rest = 1 - prop_total) %>%
  select(city_name, prop_total, prop_rest) 

pt_sales_final_percentage <- pt_sales_final_plot %>%
  pivot_longer(
    cols = c(prop_total, prop_rest),
    names_to = "type",
    values_to = "value"
  )

pt_sales_final_percentage$type <- factor(
  pt_sales_final_percentage$type,
  levels = c("prop_total", "prop_rest")
)

ggplot(pt_sales_final_percentage, aes(x = city_name,
                                      y = value,
                                      fill = type)) +
  geom_col(position = "fill") +   # 100% stacked
  scale_y_continuous(labels = scales::percent) +
  scale_fill_manual(
    values = c("prop_total" = "steelblue", "prop_rest" = "lightgray"),
    labels = c("Sales / Population", "Remaining Population")
  ) +
  labs(
    x = "City",
    y = "Percentage",
    fill = "",
    title = "Sales as Percentage of Population by City"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size = 14),
        axis.text.y = element_text(size = 14),
        legend.text = element_text(size = 12))

# Linking sales, population and rent by city

library(ggrepel)

ggplot(pt_sales_final, aes(
  x = estimated_rent,
  y = total,
  size = population,
  label = city_name
)) +
  geom_point(alpha = 0.6, color = "#2C7BB6") +
  geom_text_repel(
    size = 3,
    max.overlaps = Inf,
    box.padding = 0.5,
    point.padding = 0.3,
    segment.color = "grey50"
  ) +
  scale_size_continuous(
    range = c(3, 20),
    breaks = c(
      min(pt_sales_final$population, na.rm = TRUE),
      quantile(pt_sales_final$population, 0.25, na.rm = TRUE),
      quantile(pt_sales_final$population, 0.50, na.rm = TRUE),
      quantile(pt_sales_final$population, 0.75, na.rm = TRUE),
      max(pt_sales_final$population, na.rm = TRUE)
    ),
    labels = scales::comma,
    guide = "legend"
  ) +
  scale_y_continuous(
    limits = c(0, 1600000),
    breaks = seq(0, 1600000, 200000)
  ) +
  scale_x_continuous(
    limits = c(0, 40000),
    breaks = seq(0, 40000, 5000)
  ) +
  labs(
    title = "Relationship between Sales, Rent and Population",
    x = "Estimated Rent",
    y = "Total Sales",
    size = "Population"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size = 14),
        axis.text.y = element_text(size = 14),
        legend.text = element_text(size = 12))