---
title: "Exploring NYPD Shooting Incidents"
author: "T. Zhu"
date: "2026-08-18"
output:
  pdf_document: default
  html_document:
    df_print: paged
    code_folding: show
---

```{r setup, include=FALSE}
knitr::opts_chunk$set(echo = TRUE)
```

## Introduction

The purpose of this project is to explore patterns in the NYPD Shooting Incident dataset. I am interested in three main questions:

1. Which NYC boroughs have the most recorded shooting incidents?
2. How has the number of shooting incidents changed over time?
3. Are borough and time of day associated with whether a shooting incident resulted in murder?

## Load Package

```{r load-packages, warning=FALSE, message=FALSE}

library(tidyverse)

```

## Import and Tidy the Data

```{r import-data, message=FALSE}

# Import data directly from NYC Open Data
shooting_data <- read_csv(
  "https://data.cityofnewyork.us/api/views/833y-fsy8/rows.csv"
)

# Clean and create variables used in the analysis
shooting_data <- shooting_data %>%
  mutate(
    OCCUR_DATE = as.Date(OCCUR_DATE, "%m/%d/%Y"),
    YEAR = as.integer(format(OCCUR_DATE, "%Y")),
    HOUR = as.integer(substr(as.character(OCCUR_TIME), 1, 2))
  )

```

I converted the incident date into a date variable and created separate variables for the year and hour of each shooting. These variables will be used in the visualizations and model.

## Visualization 1: Shooting Incidents by Borough

First, I want to compare the total number of shooting incidents recorded in each borough.

```{r borough-analysis}

shootings_by_borough <- shooting_data %>%
  filter(!is.na(BORO)) %>%
  count(BORO, name = "INCIDENTS")

shootings_by_borough

```

```{r borough-plot}

ggplot(
  shootings_by_borough,
  aes(
    x = reorder(BORO, INCIDENTS),
    y = INCIDENTS
  )
) +
  geom_col() +
  labs(
    title = "Total NYPD Shooting Incidents by Borough",
    x = "Borough",
    y = "Number of Incidents"
  ) +
  theme_minimal()

```

This graph compares the total number of recorded shooting incidents among the five New York City boroughs. The differences suggest that shooting incidents are not distributed equally across the city. However, the graph does not explain why these differences exist.

## Visualization 2: Shooting Incidents Over Time

Next, I want to examine how the total number of shooting incidents has changed from year to year.

```{r yearly-analysis}

shootings_by_year <- shooting_data %>%
  filter(!is.na(YEAR)) %>%
  count(YEAR, name = "INCIDENTS")

shootings_by_year

```

```{r yearly-plot}

ggplot(
  shootings_by_year,
  aes(
    x = YEAR,
    y = INCIDENTS
  )
) +
  geom_line() +
  geom_point() +
  labs(
    title = "NYPD Shooting Incidents Over Time",
    x = "Year",
    y = "Number of Incidents"
  ) +
  theme_minimal() +
  scale_x_continuous(
    breaks = unique(shootings_by_year$YEAR)
  )

```

This graph shows how the number of recorded shooting incidents has changed over time. There are periods of increases and decreases, but the graph by itself cannot determine what caused these changes.

## Model: Murder Outcome by Borough and Time of Day

For the model, I want to examine whether the borough and time of day are associated with whether a shooting resulted in murder.

Instead of using every individual hour, I divide the day into four periods:

- Morning: 6:00 AM to 11:59 AM
- Afternoon: 12:00 PM to 5:59 PM
- Evening: 6:00 PM to 11:59 PM
- Night: 12:00 AM to 5:59 AM

```{r prepare-model-data}

model_data <- shooting_data %>%
  mutate(
    TIME_PERIOD = case_when(
      HOUR >= 6 & HOUR < 12 ~ "Morning",
      HOUR >= 12 & HOUR < 18 ~ "Afternoon",
      HOUR >= 18 & HOUR <= 23 ~ "Evening",
      HOUR >= 0 & HOUR < 6 ~ "Night",
      TRUE ~ NA_character_
    ),
    
    MURDER = as.integer(STATISTICAL_MURDER_FLAG)
  ) %>%
  filter(
    !is.na(MURDER),
    !is.na(BORO),
    !is.na(TIME_PERIOD)
  ) %>%
  mutate(
    TIME_PERIOD = factor(
      TIME_PERIOD,
      levels = c(
        "Morning",
        "Afternoon",
        "Evening",
        "Night"
      )
    )
  )

```

Because the outcome has two possibilities — murder or not murder — I use a logistic regression model.

```{r logistic-model}

murder_model <- glm(
  MURDER ~ BORO + TIME_PERIOD,
  data = model_data,
  family = binomial
)

summary(murder_model)

```

The logistic regression examines whether borough and time of day are associated with the probability that a recorded shooting incident resulted in murder.

The coefficients in the model show how each borough and time period compares with the reference categories. The p-values can be used to determine whether the relationships found in the sample are statistically significant.

However, even if a variable is statistically significant, this does not mean that borough or time of day directly causes a shooting to become fatal. Many other factors are not included in this model.

## Possible Bias and Limitations

There are several possible sources of bias in this analysis.

First, this dataset contains incidents recorded by the NYPD. It may not include every shooting that actually occurred. Differences in reporting or police activity across neighborhoods could influence what appears in the dataset.

Second, comparing boroughs using only the total number of incidents does not account for differences in population size. A borough with more residents may naturally have more incidents, so the totals should not automatically be interpreted as differences in individual risk.

Third, my model only considers borough and time of day. Whether a shooting becomes fatal could be influenced by many other variables, such as the circumstances of the incident, medical response time, location, or weapon involved.

Finally, patterns found in the data show associations rather than causal relationships. I should therefore avoid assuming that a particular time or location causes shootings or causes them to become fatal.

## Conclusion

This analysis shows that shooting incidents vary across NYC boroughs and have changed over time. The logistic regression also allows me to examine whether borough and time of day are associated with whether a shooting resulted in murder.

Although the dataset can reveal useful patterns, the results should be interpreted carefully because of possible reporting bias, differences between boroughs, and variables that are not included in the analysis.
