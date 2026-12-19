library(dplyr)
library(tidyr)
library(readr)
library(ggplot2)

# Loads household file 
households <- read_csv("data/faps_household_puf.csv",
                       col_select = c(hhnum, targetgroup, hhwgt))

head(households)
table(households$targetgroup)

items <- read_csv("data/faps_fahitem_puf.csv",
                  locale = locale(encoding = "latin1"),
                  col_select = c(hhnum, eventid, itemnum, totitemexp))

# Loads food category for each grocery item
nutrients <- read_csv("data/faps_fahnutrients.csv",
                      locale = locale(encoding = "latin1"),
                      col_select = c(hhnum, eventid, itemnum, usdafoodcat1))

# Check
nrow(items)
nrow(nutrients)


# Join each grocery item to its food category
grocery <- items %>%
  left_join(nutrients, by = c("hhnum", "eventid", "itemnum"))

# Removes items with a missing or invalid price, or no food category
grocery <- grocery %>%
  filter(!is.na(totitemexp), totitemexp >= 0,
         usdafoodcat1 %in% 1:8)

# Check
nrow(grocery)
head(grocery)



# Total spent by each household in each food category
shares <- grocery %>%
  group_by(hhnum, usdafoodcat1) %>%
  summarise(spent = sum(totitemexp), .groups = "drop")

# Fill in $0 for categories a household didn't buy
shares <- shares %>%
  complete(hhnum, usdafoodcat1 = 1:8, fill = list(spent = 0))

# Turn dollars into % of that household's total grocery spending
shares <- shares %>%
  group_by(hhnum) %>%
  mutate(total = sum(spent)) %>%
  filter(total > 0) %>%
  mutate(share = 100 * spent / total) %>%
  ungroup()

# Check
n_distinct(shares$hhnum)
head(shares, 8)



# Adds each households group and survey weight
shares <- shares %>%
  left_join(households, by = "hhnum")

# Readable names for food categories and household groups
category_labels <- c("1" = "Milk & dairy",
                     "2" = "Protein foods",
                     "3" = "Mixed dishes",
                     "4" = "Grains",
                     "5" = "Snacks & sweets",
                     "6" = "Fruit & vegetables",
                     "7" = "Beverages",
                     "8" = "Fats, oils & condiments")

group_labels <- c("4" = "SNAP",
                  "1" = "Non-SNAP <100% poverty",
                  "2" = "Non-SNAP 100-185%",
                  "3" = "Non-SNAP >=185%")

shares <- shares %>%
  mutate(category = category_labels[as.character(usdafoodcat1)],
         group = factor(group_labels[as.character(targetgroup)],
                        levels = group_labels))

# Weighted average share for each category in each group
share_table <- shares %>%
  group_by(category, group) %>%
  summarise(mean_share = weighted.mean(share, hhwgt), .groups = "drop") %>%
  pivot_wider(names_from = group, values_from = mean_share)

share_table %>% mutate(across(where(is.numeric), ~ round(.x, 1)))





# Weighted average share in long format for plotting
plot_data <- shares %>%
  group_by(category, group) %>%
  summarise(mean_share = weighted.mean(share, hhwgt), .groups = "drop")

# Order categories on x-axis
category_order <- c("Fruit & vegetables", "Protein foods", "Snacks & sweets",
                    "Beverages", "Grains", "Milk & dairy", "Mixed dishes",
                    "Fats, oils & condiments")
plot_data <- plot_data %>%
  mutate(category = factor(category, levels = category_order))

# Grouped bar chart
fig1 <- ggplot(plot_data, aes(x = category, y = mean_share, fill = group)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.75) +
  scale_fill_manual(values = c("#C25E00", "#9DB4D0", "#5F86B5", "#1F4E79")) +
  scale_x_discrete(labels = function(x) gsub(" & ", "\n& ", x)) +
  labs(title = "Share of Weekly Grocery Spending by Food Category and Household Group",
       subtitle = "USDA FoodAPS, 2012-13 (weighted means)",
       x = NULL,
       y = "% of weekly grocery spending",
       fill = "Household group") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top",
        panel.grid.major.x = element_blank())

fig1

# Save it as an image for slides
ggsave("fig1_share_by_group.png", fig1, width = 11, height = 6, dpi = 200)


# does the average spending share differ across the 4 household groups?
anova_results <- shares %>%
  group_by(category) %>%
  summarise(
    F_value = summary(aov(share ~ group))[[1]][["F value"]][1],
    p_value = summary(aov(share ~ group))[[1]][["Pr(>F)"]][1]
  ) %>%
  arrange(p_value)

anova_results


# Regression: fruit & vegetable share by household group
# (reference group = Non-SNAP >=185%)
fv <- shares %>%
  filter(category == "Fruit & vegetables") %>%
  mutate(group = relevel(droplevels(group), ref = "Non-SNAP >=185%"))

fv_model <- lm(share ~ group, data = fv)
cbind(estimate = coef(fv_model), confint(fv_model))

# Pairs bootstrap: SNAP minus Non-SNAP >=185% difference
set.seed(380)
boot_diffs <- replicate(1000, {
  d <- fv[sample(nrow(fv), replace = TRUE), ]
  mean(d$share[d$group == "SNAP"]) - mean(d$share[d$group == "Non-SNAP >=185%"])
})
quantile(boot_diffs, c(0.025, 0.975))
