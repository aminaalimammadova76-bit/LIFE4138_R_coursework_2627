#Load the tidyverse package for data manipultaion and ggplot visualization
library(tidyverse)

#Read the CSV dataset into a pumpkins_08 data frame
#Define the file name configuration at the top( so it makes easier to change into different file name)
file_name <-"pumpkins_08.csv"

#Load the dataset using the 'pumpkins_df' variable
pumpkins_df <- read_csv(file_name)

#generate statistical summaries of weight_kg column
summary(pumpkins_df$weight_kg)

#display the structure of the data(for seeing existing columns)
str(pumpkins_df)

#display the first few rows of dataset
head(pumpkins_df)

#Identify the single heaviest pumpkin by arranging weights in descending order and selecting the first row
heaviest_pumpkin <- pumpkins_df %>%
  arrange(desc(weight_lbs)) %>%
  slice(1)

#get the result of heaviest pumpkim
heaviest_pumpkin
#define a custom conversion function to transform weight from 'lbs' to 'kg'
lbs_to_kg <- function(weight_lbs) {
  weight_kg <- weight_lbs * 0.453592 # 1 pound = 0.453592 kg
  return(weight_kg)
}

#Apply the conversion function across the dataset via mutate() to create a new 'weight_kg' column in the dataset
pumpkins_df <- pumpkins_df %>%
  mutate(weight_kg = lbs_to_kg(weight_lbs))

#display all column names in the updated dataset to verify that 'weight_kg' was appended
names(pumpkins_df)

#Corrected line after revision---Replaced hardcore weight threshold (1200 and 500
#with dynamic quantiles(33% and 66%). This ensures the code works correctly
#on unseen test datasets where pumpkins might have completely different weight scales)
q33 <- quantile(pumpkins_df$weight_lbs, 0.33, na.rm = TRUE)
q66 <- quantile(pumpkins_df$weight_lbs, 0.66, na.rm = TRUE)

#Create a categorical 'weight_class' factor column based on the thresholds above
pumpkins_df <- pumpkins_df %>%
  mutate(
    weight_class = case_when(
      weight_lbs >= q66~ "heavy",
      weight_lbs >= q33 ~ "medium",
      TRUE ~ "light"
    ),
    #Convert character weight classes into an ordered factor
    weight_class = factor(weight_class, levels = c("light", "medium","heavy"))
  )

#Display a frequency table of the weight classes(to make sure it is shown in a desired way)
table(pumpkins_df$weight_class)

#Filter out missing or zero estimated weights, then build a scatter plot
pumpkin_plot <- pumpkins_df %>%
  filter(!is.na(est_weight), est_weight > 0) %>%
  ggplot(
    aes(x = est_weight, y = weight_lbs, colour = weight_class)) +
  #Added a dashed diagonal reference line (y =x)
  #to visually benchmark how closely estimated weight match actual weights
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", colour = "grey50", linewidth = 0.7) +
  #Increased point size and transparency a bit for better visibility
  geom_point(alpha = 0.65, size = 1.8) +
  coord_cartesian(xlim = c(0, 3000), ylim = c(0, 3000)) +
  #Applied the 'Set2' Brewer palette and legend labels for a clear appearance
  scale_colour_brewer(palette = "Set2", labels = c("Light", "Medium", "Heavy")) +
  labs(
    x = "Estimated Weight(lbs)",
    y = "Actual Weight (lbs)",
    colour = "Weight Class"
  ) +
  #Placed the legend at the top, and removed minor grid lines to reduce visual clutter
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "top",
    panel.grid.minor = element_blank()
  )

#Save the scatter plot as a PNG file with 300 DPI print quality
ggsave("weight_comparison_plot.png", plot = pumpkin_plot, width = 8, height = 6, dpi = 300)

#Display the scatter plot object to view
pumpkin_plot

#List all unique country names present in the dataset
sort(unique(pumpkins_df$country))

#Corrected line after revision---Replaced hardcoded country filters(Switzerland, UK, Italy)
#with a top 3 selection based on record frequency. This prevents the filtered dataset from
#becoming empty if an unseen test dataset contains completely different countries
top_countries <- pumpkins_df %>%
  count(country, sort = TRUE) %>%
  slice_head(n = 3) %>%
  pull(country)

#Filter the dataset to retain only records from the top 3 most frequent countries
filtered_pumpkins <- pumpkins_df %>%
  filter(country %in% top_countries)
#export the filtered dataset to CSV file
write.csv(filtered_pumpkins, "pumpkins_filtered.csv", row.names = FALSE)

#Group the filtered data both country and calculates the mean weight in kg annd sample count
country_mean_weight <- filtered_pumpkins %>%
  group_by(country) %>%
  summarise(
    mean_weight_kg = mean(weight_kg, na.rm = TRUE),
    count = n()
  )
#print the country mean weight summary table
country_mean_weight
#Group the filtered data by both country and variety to calculate subgroup mean weights
variety_country_mean <- filtered_pumpkins %>%
  group_by(country, variety) %>%
  summarise(
    mean_weight_kg = mean(weight_kg, na.rm = TRUE),
    count = n()
  )

#open that summary table
View(variety_country_mean)

#Create a boxplot visualizing pumpkin weight distributions across the selected countries
p_boxplot <- ggplot(filtered_pumpkins, aes(x = country, y = weight_kg, fill = country)) +
  #Added dark grey borders, semi-transparent outlier points, and a narrow box width (0.5) for sharper view
  geom_boxplot(alpha = 0.85, colour = "grey30",outlier.alpha = 0.4, width = 0.5) +
  #For visual consistency the same palette as plot 1
  scale_fill_brewer(palette = "Set2") +
  labs(
    x = "Countries",
    y = "Weight(kg)",
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "none",
    #Removed vertical major grid lines since the X-axis is categorical
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank()
  )

#Save the boxplot as a 300 DPI resolution PNG image
ggsave("counrty_weight_boxplot.png", plot = p_boxplot, width = 8, height = 6, dpi = 300)

#Create a faceted boxplot showing weight distributions per country split into subplots for each variety
p_subplot <- ggplot(filtered_pumpkins, aes(x = country, y = weight_kg, fill = country)) +
  geom_boxplot(alpha = 0.85, colour = "grey30",outlier.alpha = 0.4, width = 0.6) +
  facet_wrap(~variety, scales = "free_y") +
  scale_fill_brewer(palette = "Set2") +
  labs(
    x = "Countries",
    y = "Weight",
    fill = "Country"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    #Styled facet panel headers with a subtle grey banner and bold text
    #so individual variety subplots are clearly seperated
    strip.background = element_rect(fill = "grey92", colour = NA),
    strip.text = element_text(face = "bold", size = 10),
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "bottom",
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank()
  )
#Save the facet subplot as PNG image
ggsave("variety_facet_plot.png", plot = p_subplot, width = 10, height = 8, dpi = 300)

