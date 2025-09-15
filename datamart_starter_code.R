# DataMart Analytics - Starter Code for Visualization Case
# DNSC 6323 Data Visualization
# 
# This script provides basic setup and examples to get you started.
# Read all comments carefully - they contain important guidance!

# SECTION 1: LOAD REQUIRED LIBRARIES ------------------------------------------
# These are the main packages you'll need for this assignment
library(tidyverse)  # Includes ggplot2, dplyr, tidyr, and other useful packages
library(scales)     # For formatting axes (like dollar signs, percentages)
library(viridis)    # Color-blind friendly color palettes

# Optional but helpful packages (uncomment if you want to use them):
# library(patchwork)  # For combining multiple plots into one figure
# library(GGally)     # For scatterplot matrices and parallel coordinate plots
# library(corrplot)   # For correlation matrices
# library(ggrepel)    # For better text label placement

# SECTION 2: SET UP CONSISTENT THEME ------------------------------------------
# This creates a clean, professional look for all your plots
# You can modify this or create your own theme
theme_set(theme_minimal(base_size = 11))

# Here's a custom theme function you can use and modify
theme_datamart <- function() {
  theme_minimal() +
    theme(
      # Title formatting
      plot.title = element_text(size = 14, face = "bold", hjust = 0),
      plot.subtitle = element_text(size = 11, color = "gray40"),
      plot.caption = element_text(size = 8, color = "gray50"),
      
      # Axis formatting
      axis.title = element_text(size = 10),
      axis.text = element_text(size = 9),
      
      # Legend formatting
      legend.title = element_text(size = 10, face = "bold"),
      legend.text = element_text(size = 9),
      
      # Grid lines (remove minor grid lines for cleaner look)
      panel.grid.minor = element_blank()
    )
}

# SECTION 3: LOAD THE DATA -----------------------------------------------------
# Make sure the file path is correct for your setup
# The data file should be in your 'data' folder

datamart_raw <- read_csv("data/datamart_customer_analytics.csv")

# Always check that your data loaded correctly!
# This shows the structure of your data
glimpse(datamart_raw)

# Check dimensions (should be 2240 rows and 29 columns)
dim(datamart_raw)

# Look at the first few rows
head(datamart_raw)

# SECTION 4: DATA PREPARATION --------------------------------------------------
# Create new variables that might be useful for your analysis
# This is called "feature engineering"

datamart <- datamart_raw %>%
  mutate(
    # Calculate customer age from birth year
    # Assuming current year is 2025 for this case
    Age = 2025 - Year_Birth,
    
    # Calculate total spending across all product categories
    # This sums up all six spending columns
    Total_Spending = MntWines + MntFruits + MntMeatProducts + 
                    MntFishProducts + MntSweetProducts + MntGoldProds,
    
    # Calculate total number of children in household
    Total_Children = Kidhome + Teenhome,
    
    # Calculate total number of accepted campaigns
    # This helps identify customers who respond to marketing
    Total_Campaigns_Accepted = AcceptedCmp1 + AcceptedCmp2 + 
                               AcceptedCmp3 + AcceptedCmp4 + AcceptedCmp5,
    
    # Calculate total purchases across all channels
    Total_Purchases = NumWebPurchases + NumCatalogPurchases + NumStorePurchases,
    
    # Create income groups for easier visualization
    # cut() divides continuous variables into categories
    Income_Group = cut(Income, 
                      breaks = c(0, 30000, 50000, 70000, 100000, Inf),
                      labels = c("<$30K", "$30-50K", "$50-70K", "$70-100K", ">$100K"),
                      na.rm = TRUE),
    
    # Create age groups
    Age_Group = cut(Age, 
                   breaks = c(0, 30, 40, 50, 60, 70, Inf),
                   labels = c("<30", "30-39", "40-49", "50-59", "60-69", "70+"),
                   na.rm = TRUE),
    
    # Create a binary variable for whether customer has children
    Has_Children = ifelse(Total_Children > 0, "Has Children", "No Children"),
    
    # Create a customer value segment based on spending
    # You might want to refine this based on your analysis
    Value_Segment = case_when(
      Total_Spending < 250 ~ "Low Value",
      Total_Spending < 750 ~ "Medium Value", 
      Total_Spending < 1500 ~ "High Value",
      TRUE ~ "Very High Value"
    )
  )

# Check for missing values - important for data quality!
missing_summary <- datamart %>%
  summarise_all(~sum(is.na(.))) %>%
  pivot_longer(everything(), names_to = "Variable", values_to = "Missing_Count") %>%
  filter(Missing_Count > 0)

print("Variables with missing values:")
print(missing_summary)

# SECTION 5: BASIC EXPLORATORY VISUALIZATIONS ---------------------------------
# These examples show different visualization techniques
# You should expand on these for your analysis

# EXAMPLE 1: Single Variable Distribution (Histogram)
# This shows how to create a histogram with proper labels
ggplot(datamart, aes(x = Total_Spending)) +
  geom_histogram(bins = 30,          # Number of bins - experiment with this!
                 fill = "steelblue",  # Bar color
                 color = "white",     # Border color
                 alpha = 0.8) +       # Transparency (0 = transparent, 1 = opaque)
  scale_x_continuous(
    labels = dollar_format(),        # Adds dollar signs to axis
    breaks = seq(0, 2500, 500)       # Where to put axis labels
  ) +
  labs(
    title = "Distribution of Customer Total Spending",
    subtitle = "Two-year spending across all product categories",
    x = "Total Spending (USD)",
    y = "Number of Customers",
    caption = "Source: DataMart Customer Database"
  ) +
  theme_datamart()

# EXAMPLE 2: Comparing Groups (Box Plot)
# This shows distributions across categories
ggplot(datamart, aes(x = Education, y = Total_Spending)) +
  geom_boxplot(fill = "lightblue",    # Box fill color
               alpha = 0.5,            # Transparency
               outlier.color = "red", # Color for outlier points
               outlier.size = 2) +    # Size of outlier points
  scale_y_continuous(labels = dollar_format()) +
  labs(
    title = "Spending Distribution by Education Level",
    subtitle = "Box plots show median, quartiles, and outliers",
    x = "Education Level",
    y = "Total Spending (USD)"
  ) +
  theme_datamart() +
  # Rotate x-axis labels if they overlap
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# EXAMPLE 3: Relationship Between Two Variables (Scatterplot)
# Shows correlation between income and spending
# Note: filter(!is.na(Income)) removes rows where Income is missing
ggplot(datamart %>% filter(!is.na(Income)), 
       aes(x = Income, y = Total_Spending)) +
  geom_point(alpha = 0.4,           # Transparency helps with overplotting
             size = 2,               # Point size
             color = "darkblue") +
  geom_smooth(method = "lm",        # Add linear trend line
              se = TRUE,             # Show confidence interval
              color = "red",
              linetype = "dashed") +
  scale_x_continuous(labels = dollar_format()) +
  scale_y_continuous(labels = dollar_format()) +
  labs(
    title = "Relationship Between Income and Spending",
    subtitle = "Each point represents one customer",
    x = "Annual Household Income (USD)",
    y = "Total Spending (USD)",
    caption = "Red line shows linear trend with 95% confidence interval"
  ) +
  theme_datamart()

# EXAMPLE 4: Categorical Comparisons (Bar Chart)
# Count of customers by marital status
ggplot(datamart, aes(x = Marital_Status)) +
  geom_bar(fill = "darkgreen",      # Bar color
           alpha = 0.7) +
  geom_text(stat = "count",         # Add count labels on bars
            aes(label = after_stat(count)),
            vjust = -0.5) +
  labs(
    title = "Customer Distribution by Marital Status",
    x = "Marital Status",
    y = "Number of Customers"
  ) +
  theme_datamart() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# SECTION 6: MORE ADVANCED VISUALIZATION TECHNIQUES ---------------------------

# TECHNIQUE 1: Faceting (Small Multiples)
# This creates separate panels for each group
ggplot(datamart %>% filter(!is.na(Income)), 
       aes(x = Income, y = Total_Spending)) +
  geom_point(alpha = 0.3, size = 1) +
  facet_wrap(~ Education,           # Create one panel per education level
             scales = "free_y",      # Allow y-axis to vary (or use "fixed")
             ncol = 3) +             # Number of columns
  scale_x_continuous(labels = dollar_format(scale = 0.001, suffix = "K")) +
  scale_y_continuous(labels = dollar_format()) +
  labs(
    title = "Income vs. Spending Across Education Levels",
    subtitle = "Each panel shows a different education group",
    x = "Income (thousands)",
    y = "Total Spending"
  ) +
  theme_datamart() +
  theme(strip.text = element_text(face = "bold"))  # Bold facet labels

# TECHNIQUE 2: Heatmap for Categorical vs Categorical
# This requires aggregating data first
heatmap_data <- datamart %>%
  group_by(Education, Marital_Status) %>%
  summarise(
    Avg_Spending = mean(Total_Spending, na.rm = TRUE),
    .groups = "drop"
  )

ggplot(heatmap_data, aes(x = Education, y = Marital_Status, fill = Avg_Spending)) +
  geom_tile(color = "white",        # White borders between tiles
            size = 0.5) +
  geom_text(aes(label = round(Avg_Spending, 0)),  # Add values in cells
            color = "white",
            size = 3) +
  scale_fill_viridis_c(              # Color-blind friendly palette
    name = "Avg Spending\n(USD)",
    labels = dollar_format()
  ) +
  labs(
    title = "Average Spending by Education and Marital Status",
    subtitle = "Darker colors indicate higher spending",
    x = "Education Level",
    y = "Marital Status"
  ) +
  theme_datamart() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# TECHNIQUE 3: Density Plot for Overlapping Distributions
# Useful for comparing distributions of multiple groups
ggplot(datamart, aes(x = Total_Spending, fill = Has_Children)) +
  geom_density(alpha = 0.5) +        # Semi-transparent to see overlap
  scale_fill_manual(values = c("steelblue", "coral")) +  # Custom colors
  scale_x_continuous(labels = dollar_format()) +
  labs(
    title = "Spending Distribution: Customers With vs Without Children",
    subtitle = "Overlapping density curves show distribution differences",
    x = "Total Spending (USD)",
    y = "Density",
    fill = "Family Status"
  ) +
  theme_datamart()

# SECTION 7: HANDLING COMMON CHALLENGES ---------------------------------------

# CHALLENGE 1: Overplotting in scatterplots
# When you have many points overlapping, try these solutions:

# Solution A: Add transparency (alpha)
# Already shown in examples above with alpha = 0.3 or 0.4

# Solution B: Use 2D density contours
ggplot(datamart %>% filter(!is.na(Income)), 
       aes(x = Income, y = Total_Spending)) +
  geom_density_2d(color = "blue") +  # Contour lines
  geom_point(alpha = 0.1, size = 0.5) +  # Very transparent points
  scale_x_continuous(labels = dollar_format()) +
  scale_y_continuous(labels = dollar_format()) +
  labs(title = "2D Density Contours Help Show Data Concentration") +
  theme_datamart()

# Solution C: Use hexagonal binning (requires hexbin package)
# install.packages("hexbin")  # Uncomment to install if needed
# library(hexbin)
# ggplot(datamart %>% filter(!is.na(Income)), 
#        aes(x = Income, y = Total_Spending)) +
#   geom_hex(bins = 30) +
#   scale_fill_viridis_c() +
#   theme_datamart()

# CHALLENGE 2: Too many categories
# If you have many categories, consider:
# - Grouping less common categories into "Other"
# - Showing only top N categories
# - Using facets instead of color

# CHALLENGE 3: Different scales
# When variables have very different ranges, consider:
# - Standardizing (z-scores)
# - Log transformations
# - Separate y-axes (use with caution!)

# SECTION 8: SAVING YOUR PLOTS -------------------------------------------------
# Always save your final plots in high quality!

# Create a plot and store it in a variable
my_plot <- ggplot(datamart, aes(x = Total_Spending)) +
  geom_histogram(bins = 30, fill = "darkblue", alpha = 0.7) +
  theme_datamart()

# Save the plot (uncomment to actually save)
# ggsave(filename = "outputs/figures/spending_distribution.png", 
#        plot = my_plot,
#        width = 10,        # Width in inches
#        height = 6,        # Height in inches
#        dpi = 300)         # Resolution (300 is good for presentations)

# SECTION 9: TIPS FOR YOUR ANALYSIS --------------------------------------------

# TIP 1: Always label your axes clearly with units
# TIP 2: Use color purposefully, not decoratively
# TIP 3: Consider your audience - what do they need to see?
# TIP 4: Test different encodings - position is most accurate, then length, then color
# TIP 5: Include sample sizes in subtitles or captions when relevant
# TIP 6: Check if your bar charts should start at zero (usually yes!)
# TIP 7: For comparing distributions, align the scales when possible
# TIP 8: Write informative titles that convey the main message
# TIP 9: Use subtitles to provide context
# TIP 10: Always cite your data source in the caption

# REMEMBER: The goal is to create clear, effective visualizations that
# reveal patterns in the data. Focus on design choices and be able to
# explain WHY you made each decision using course frameworks!