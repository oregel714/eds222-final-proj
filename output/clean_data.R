### Analyzing extent of data


# Load necessary packages
library(tidyverse) 
library(janitor)
library(gt)


## Clean data 

# Load in dataframe
cal_data <- read.csv(here::here("data", "calenviroscreen50_070126.csv"))

# Filter to Orange County
oc <- cal_data |> 
    filter(county == 'Orange')

# Filter to columns of interest 
oc_filtered <- oc |> 
    select(c('tract', 'diesel', 'pov', 'traffic', 'pm','ACS2024Pop'))

# Check for NA values
oc_filtered[is.na(oc_filtered$tract), ]
oc_filtered[is.na(oc_filtered$diesel), ]
oc_filtered[is.na(oc_filtered$pov), ]
oc_filtered[is.na(oc_filtered$traffic), ]
oc_filtered[is.na(oc_filtered$pm), ]
oc_filtered[is.na(oc_filtered$ACS2024Pop), ]


# Drop rows with NA values 
oc_ready <- oc_filtered[-c(77, 613), ]

# Check if NAs got dropped
nrow(oc_ready)


# Graph distribution of raw diesel data
raw_plot <- ggplot(oc_ready, 
    aes(x = diesel)
    ) +
    geom_histogram(
                bins = 40, 
                fill = "grey", 
                color = "white"
                ) +
  # TODO: confirm diesel units in the CalEnviroScreen 5.0 docs
  labs(x = "Diesel PM (tons/yr)", 
        y = "Number of tracts",
       title = "Raw Diesel Data Distribution") +
  theme_minimal()



# Transform diesel into log(diesel)
oc_transformed <- oc_ready |> 
    mutate(
        log_diesel = log(diesel)
    )


# Plot distriubtion using log_diesel
diesel_plot <- ggplot(oc_transformed, 
    aes(x = log_diesel)
    ) +
    geom_histogram(
            bins = 40, 
            fill = "cornflowerblue", 
            color = "white"
            ) +
    labs(x = "log(Diesel PM)", 
        y = NULL,
       title = "Log-transformed Diesel Data") +
  theme_minimal()


# Models 1 and 2
# Simple regression
model_1 <- lm(log_diesel ~ pov, data = oc_transformed)

# Multiple linear regression
model_2 <- lm(log_diesel ~ pov + traffic, data = oc_transformed)


