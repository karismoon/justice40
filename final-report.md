Diabetes & Other Disadvantages
================
Karis, Trevor, Khoi
2026-11-30

- [Data](#data)
- [EDA](#eda)
- [Top 10 Analysis](#top-10-analysis)
- [Diabetes](#diabetes)
  - [State](#state)
  - [Travel barriers](#travel-barriers)
- [Uncertainty](#uncertainty)

# Data

Our data is from the Climate and Economic Justice Screening Tool
(CEJST), which was created by the Council on Environmental Quality in
December 2024 to determine disadvantaged census tracts in the US. Public
access through the White House was discontinued on January 22, 2025, but
independent groups took the data and made it available online again. It
takes data from multiple different government sources, calculates the
percentiles for each category of data, then uses the percentiles to
determine if the tract is disadvantaged or not. There are eight
different categories of criteria that determine if a census tract is
disadvantaged, with varying numbers of criteria in each category. The
criteria that we used in our report are:

- Diabetes - from Population Level Analysis and Community EStimates
  (PLACES) data, a collaboration between the Centers for Disease Control
  and Prevention (CDC), the Robert Wood Johnson Foundation, and the CDC
  Foundation, which gets its data from analysis on American Community
  Survey (ACS) and Behavioral Risk Factor Surveillance System (BRFSS).
  These are both data collected from telephone surveys.
- Transportation barriers - from the Department of Transportation
  (DOT)’s USDOT Transportation Disadvantaged Communities April 2022,
  which is built from the CDC Social Vulnerability Index, ACS, US
  Environmental Protection Agency (EPA) Smart Location Map, and the U.S.
  Department of Housing and Urban Development (HUD) Location
  Affordability Index.
- Poverty - from the Census Bureau’s American Community Survey (ACS).
  The measure is the share of people living at or below 100% of the
  federal poverty level. The ACS is a continuous survey of a sample of
  addresses, collected by internet and mail with telephone and in person
  follow up. It is used in the workforce development category, together
  with the education condition. For American Samoa, Guam, the Northern
  Mariana Islands, and the U.S. Virgin Islands, Decennial Census is used
  as the source instead.
- Census data - from the U.S. Census Bureau’s American Community Survey
  (ACS). CEJST uses it to identify and locate each tract by state and
  county, and to describe who lives there through race/ethnicity, age,
  and total population. The 2020 Decennial Census is used for the
  territories not covered by the ACS (American Samoa, Guam, the Northern
  Mariana Islands, and the U.S. Virgin Islands).
- Low Median Income - from the Census Bureau’s American Community Survey
  (ACS). It is the tract’s median income divided by the median income of
  its metropolitan area, or of the state for rural tracts. A lower value
  means lower income relative to the surrounding area, so the tool
  reverses the percentiles.
- Asthma - from CDC’s PLACES data, which estimates rates for each census
  tract. It is based on the Behavioral Risk Factor Surveillance System
  (BRFSS), a telephone survey of adults, combined with Census population
  data in a statistical model. The measure is the share of people who
  say a health professional told them they have asthma and that they
  still have it, so it is self-reported.
- Energy burden - from the Department of Energy’s Low Income Energy
  Affordability Data (LEAD) Tool. The value is the average household’s
  annual energy cost divided by average household income. It is a
  modeled estimate, built from ACS data on households plus energy use
  data from the Energy Information Administration, and not a direct
  measurement of each tract’s energy bills.
- Life expectancy - from CDC’s U.S. Small Area Life Expectancy Estimates
  Project (USALEEP). It is built from death records collected through
  state vital statistics systems and population counts from the Census
  Bureau, using statistical methods to produce estimates for small
  areas.
- Unemployment - from the Census Bureau’s American Community Survey
  (ACS). It is the number of unemployed people as a share of the labor
  force.
- Housing burden - from the Department of Housing and Urban
  Development’s Comprehensive Housing Affordability Strategy (CHAS)
  data. CHAS is built from ACS survey data prepared for HUD. The measure
  is the share of households earning less than 80% of the area median
  family income that also spend more than 30% of their income on
  housing.
- Heart disease - from the CDC’s PLACES data, with the BRFSS survey and
  modeling. The measure is the share of adults 18 and older who report
  ever being told by a health professional that they had angina or
  coronary heart disease, so it is self-reported.
- Linguistic isolation - from the Census Bureau’s American Community
  Survey (ACS). It is the share of households where no one over age 14
  speaks English very well.

# EDA

``` r
library(tidyverse)
```

    ## Warning: package 'tidyverse' was built under R version 4.5.3

    ## Warning: package 'ggplot2' was built under R version 4.5.3

    ## Warning: package 'tibble' was built under R version 4.5.3

    ## Warning: package 'tidyr' was built under R version 4.5.3

    ## Warning: package 'readr' was built under R version 4.5.3

    ## Warning: package 'purrr' was built under R version 4.5.3

    ## Warning: package 'dplyr' was built under R version 4.5.3

    ## Warning: package 'stringr' was built under R version 4.5.3

    ## Warning: package 'forcats' was built under R version 4.5.3

    ## Warning: package 'lubridate' was built under R version 4.5.3

    ## ── Attaching core tidyverse packages ──────────────────────── tidyverse 2.0.0 ──
    ## ✔ dplyr     1.2.1     ✔ readr     2.2.0
    ## ✔ forcats   1.0.1     ✔ stringr   1.6.0
    ## ✔ ggplot2   4.0.3     ✔ tibble    3.3.1
    ## ✔ lubridate 1.9.5     ✔ tidyr     1.3.2
    ## ✔ purrr     1.2.2     
    ## ── Conflicts ────────────────────────────────────────── tidyverse_conflicts() ──
    ## ✖ dplyr::filter() masks stats::filter()
    ## ✖ dplyr::lag()    masks stats::lag()
    ## ℹ Use the conflicted package (<http://conflicted.r-lib.org/>) to force all conflicts to become errors

``` r
library(broom)
```

    ## Warning: package 'broom' was built under R version 4.5.3

``` r
filename <- "./data/2.0-communities.csv"
df_data <- read_csv(filename)
```

    ## Rows: 74134 Columns: 136
    ## ── Column specification ────────────────────────────────────────────────────────
    ## Delimiter: ","
    ## chr  (4): Census tract 2010 ID, County Name, State/Territory, Names of Triba...
    ## dbl (83): Percent Black or African American alone, Percent American Indian /...
    ## lgl (49): Identified as disadvantaged without considering neighbors, Identif...
    ## 
    ## ℹ Use `spec()` to retrieve the full column specification for this data.
    ## ℹ Specify the column types or set `show_col_types = FALSE` to quiet this message.

``` r
theme_common <- function() {
  theme_minimal() %+replace%
  theme(
    axis.text.x = element_text(size = 12),
    axis.text.y = element_text(size = 12),
    axis.title.x = element_text(margin = margin(4, 4, 4, 4), size = 16),
    axis.title.y = element_text(margin = margin(4, 4, 4, 4), size = 16, angle = 90),

    legend.title = element_text(size = 16),
    legend.text = element_text(size = 12),

    strip.text.x = element_text(size = 12),
    strip.text.y = element_text(size = 12),

    panel.grid.major = element_line(color = "grey90"),
    panel.grid.minor = element_line(color = "grey90"),

    aspect.ratio = 4 / 4,

    plot.margin = unit(c(t = +0, b = +0, r = +0, l = +0), "cm"),
    plot.title = element_text(size = 18),
    plot.title.position = "plot",
    plot.subtitle = element_text(size = 16),
    plot.caption = element_text(size = 12)
  )
}
```

``` r
df_criteria <-
  df_data %>% 
  select(
    starts_with('Greater than'), 
    -`Greater than or equal to the 90th percentile for share of the tract's land area that is covered by impervious surface or cropland as a percent`,
    -`Greater than or equal to the 90th percentile for share of properties at risk of fire in 30 years`,
    -`Greater than or equal to the 90th percentile for share of properties at risk of flood in 30 years`,
    `Tract experienced historic underinvestment and remains low income`,
    `There is at least one abandoned mine in this census tract and the tract is low income.`,
    `There is at least one Formerly Used Defense Site (FUDS) in the tract and the tract is low income.`) %>% 
  summarize(across(everything(), \(x) sum(x, na.rm = TRUE))) %>% 
  pivot_longer(everything(), names_to = "criteria", values_to = "total") %>%
  mutate(
    criteria = str_remove(criteria, "^Greater than or equal to the 90th percentile for "),
    criteria = str_remove(criteria, " and is low income\\?$")
  )

df_criteria %>% 
  arrange(desc(total))
```

    ## # A tibble: 32 × 2
    ##    criteria                                                                total
    ##    <chr>                                                                   <int>
    ##  1 households in linguistic isolation and has low HS attainment?            6690
    ##  2 diabetes                                                                 6607
    ##  3 households at or below 100% federal poverty level and has low HS attai…  6542
    ##  4 housing burden                                                           6480
    ##  5 unemployment and has low HS attainment?                                  6427
    ##  6 asthma                                                                   6391
    ##  7 low median household income as a percent of area median income and has…  6279
    ##  8 energy burden                                                            6140
    ##  9 low life expectancy                                                      5856
    ## 10 heart disease                                                            5688
    ## # ℹ 22 more rows

``` r
df_criteria %>%
  mutate(criteria = str_wrap(criteria, width = 45)) %>%
  ggplot(aes(reorder(criteria, total), total)) +
  geom_col() +
  geom_text(aes(label = scales::comma(total)), hjust = -0.1, size = 3.5) +
  scale_y_continuous(
    labels = scales::comma,
    expand = expansion(mult = c(0, 0.1))
  ) +
  coord_flip() +
  theme_common() +
  labs(
    title = "Number of census tracts meeting each CEJST burden criteria",
    x = NULL,
    y = "Number of tracts"
  )
```

![](final-report_files/figure-gfm/unnamed-chunk-1-1.png)<!-- -->

Here, we listed out all the criteria to get an intial understanding of
what criteria there are. It was hard to sift through this, but the top
ten were the following: - Households in linguistic isolation and has low
HS attainment? - Diabetes - Household at or below 100% federal poverty
level and has low HS attainment? - Housing burden - Unemployment and has
low HS attainment - Asthma - Low median household income as a percent of
area median income and has low HS attainment? - Energy burden - Low life
expectancy - Heart Disease

After that there was a steep fall-off.

Most of the criteria are paired with having low income, so a tract is
only considered disadvantaged if it meets that criteria along with being
low income. To make the graph and list easier to read, we filtered out
the part of the criteria about being low income. Some of the criteria
are paired with having low high school attainment, so those dual
criteria still show.

From here, we decided to isolate the top 10 variables and find
correlation between these variables in given tracts. Our question going
forward was: Are there any unexpected interactions between the top 10
criteria for being disadvantaged?

# Top 10 Analysis

``` r
# Pick out the variables of interest

df_top_10_criteria <- df_data %>%
  rename(
    tract = `Census tract 2010 ID`,
    state = `State/Territory`,
    pop = `Total population`,
    
    linguistic_isolation =  `Greater than or equal to the 90th percentile for households in linguistic isolation and has low HS attainment?`,
    linguistic_isolation_percentile =  `Linguistic isolation (percent) (percentile)`,
    
    diabetes = `Greater than or equal to the 90th percentile for diabetes and is low income?`,
    diabetes_percentile =  `Diagnosed diabetes among adults aged greater than or equal to 18 years (percentile)`,
    
    poverty = `Greater than or equal to the 90th percentile for households at or below 100% federal poverty level and has low HS attainment?`,
    poverty_percentile = `Percent of individuals < 100% Federal Poverty Line (percentile)`,
    
    housing_burden =  `Greater than or equal to the 90th percentile for housing burden and is low income?`,
    housing_burden_percentile = `Housing burden (percent) (percentile)`,
    
    unemployment =  `Greater than or equal to the 90th percentile for unemployment and has low HS attainment?`,
    unemployment_percentile = `Unemployment (percent) (percentile)`,
    
    asthma =  `Greater than or equal to the 90th percentile for asthma and is low income?`,
    asthma_percentile =  `Current asthma among adults aged greater than or equal to 18 years (percentile)`,
    
    low_income = `Greater than or equal to the 90th percentile for low median household income as a percent of area median income and has low HS attainment?`,
    low_income_percentile =  `Low median household income as a percent of area median income (percentile)`,
    
    energy_burden =  `Greater than or equal to the 90th percentile for energy burden and is low income?`,
    energy_burden_percentile = `Energy burden (percentile)`,
    
    life_expectancy =  `Greater than or equal to the 90th percentile for low life expectancy and is low income?`,
    life_expectancy_percentile =  `Low life expectancy (percentile)`,
    
    heart_disease =  `Greater than or equal to the 90th percentile for heart disease and is low income?`,
    heart_disease_percentile = `Coronary heart disease among adults aged greater than or equal to 18 years (percentile)`,
    
    total_criteria = `Total threshold criteria exceeded`,
    total_categories = `Total categories exceeded`
  ) %>%
  filter(pop > 0) %>% 
  select(
    tract, state, pop, 
    linguistic_isolation, linguistic_isolation_percentile,
    diabetes, diabetes_percentile,
    poverty, poverty_percentile,
    housing_burden, housing_burden_percentile,
    unemployment, unemployment_percentile,
    asthma, asthma_percentile,
    low_income, low_income_percentile,
    energy_burden, energy_burden_percentile,
    life_expectancy, life_expectancy_percentile,
    heart_disease, heart_disease_percentile,
    total_criteria, total_categories
    ) %>% 
  drop_na()

cor_mat <-
  df_top_10_criteria %>%
  select(where(is.numeric), -tract, -state) %>%
  cor(use = "pairwise.complete.obs")

cor_mat %>%
  as_tibble(rownames = "var1") %>%
  pivot_longer(-var1, names_to = "var2", values_to = "r") %>%
  ggplot(aes(var1, var2, fill = r)) +
  geom_tile() +
  scale_fill_gradient2(limits = c(-1, 1), name = "Correlation (r)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90, hjust = 1)) +
  labs(
    title = "Correlation between CEJST burden indicators",
    x = NULL,
    y = NULL
  )
```

![](final-report_files/figure-gfm/unnamed-chunk-2-1.png)<!-- -->

Observations: - Population has a negative correlation with every
criteria. This means bigger counties are less likely to have any of
these disadvantaged criteria. - Poverty and low income unsurprisingly
have a high correlation. - Expected high correlations: heart disease and
diabetes, low income and housing burden. - Unexpected high correlations:
energy burden and heart disease, asthma and energy burden.

``` r
df_criteria_correlation <-
  df_top_10_criteria %>% 
  filter(total_criteria > 0) %>% 
  select(!contains("_percentile"), -tract, -state, -pop) %>%
  mutate(
    across(
      -c(total_criteria, total_categories),
      ~ if_else(.x, total_criteria, 0)
    )
  ) %>%
  select(-total_criteria, -total_categories) %>%
  summarize(across(everything(), \(x) mean(x, na.rm = TRUE))) %>%
  pivot_longer(everything(), names_to = "criteria", values_to = "total")

df_criteria_correlation %>%
  mutate(criteria = str_to_sentence(str_replace_all(criteria, "_", " "))) %>%
  ggplot(aes(reorder(criteria, total), total)) +
  geom_col() +
  geom_text(aes(label = round(total, 2)), hjust = -0.1, size = 3.5) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
  coord_flip() +
  theme_common() +
  labs(
    title = "Contribution of each burden criterion to total criteria exceeded",
    x = NULL,
    y = "Average total criteria exceeded"
  )
```

![](final-report_files/figure-gfm/unnamed-chunk-3-1.png)<!-- -->

This graph shows the average number of criteria for all the county
tracts with a specific criteria. We were surprised to see that county
tracts with diabetes have the highest average number of criteria so we
decided to look further into diabetes to see if there were any
interesting findings.

# Diabetes

``` r
# top 10 variables: linguistic_isolation, diabetes, poverty, housing_burden, unemployment, asthma, low_income, energy_burden, life_expectancy, heart_disease

linguistic_fit <- 
  lm(
    linguistic_isolation ~ diabetes + poverty + housing_burden + unemployment + asthma + low_income + energy_burden + life_expectancy + heart_disease,
    data = df_top_10_criteria
  ) %>% tidy()

diabetes_fit <- 
  lm(
    diabetes ~ poverty + housing_burden + unemployment + asthma + low_income + energy_burden + life_expectancy + heart_disease + linguistic_isolation,
    data = df_top_10_criteria
  ) %>% tidy()

poverty_fit <- 
  lm(
    poverty ~ diabetes + housing_burden + unemployment + asthma + low_income + energy_burden + life_expectancy + heart_disease + linguistic_isolation,
    data = df_top_10_criteria
  ) %>% tidy()

housing_burden_fit <- 
  lm(
    housing_burden ~ diabetes + poverty + unemployment + asthma + low_income + energy_burden + life_expectancy + heart_disease + linguistic_isolation,
    data = df_top_10_criteria
  ) %>% tidy()

unemployment_fit <- 
  lm(
    unemployment ~ diabetes + poverty + housing_burden + asthma + low_income + energy_burden + life_expectancy + heart_disease + linguistic_isolation,
    data = df_top_10_criteria
  ) %>% tidy()

asthma_fit <- 
  lm(
    asthma ~ diabetes + poverty + housing_burden + unemployment + low_income + energy_burden + life_expectancy + heart_disease + linguistic_isolation,
    data = df_top_10_criteria
  ) %>% tidy()

low_income_fit <- 
  lm(
    low_income ~ diabetes + poverty + housing_burden + unemployment + asthma + energy_burden + life_expectancy + heart_disease + linguistic_isolation,
    data = df_top_10_criteria
  ) %>% tidy()

energy_burden_fit <- 
  lm(
    energy_burden ~ diabetes + poverty + housing_burden + unemployment + asthma + low_income + life_expectancy + heart_disease + linguistic_isolation,
    data = df_top_10_criteria
  ) %>% tidy()

life_expectancy_fit <- 
  lm(
    life_expectancy ~ diabetes + poverty + housing_burden + unemployment + asthma + low_income + energy_burden + heart_disease + linguistic_isolation,
    data = df_top_10_criteria
  ) %>% tidy()

heart_disease_fit <- 
  lm(
    heart_disease ~ diabetes + poverty + housing_burden + unemployment + asthma + low_income + energy_burden + life_expectancy + linguistic_isolation,
    data = df_top_10_criteria
  ) %>% tidy()

linguistic_fit %>% arrange(desc(estimate))
```

    ## # A tibble: 10 × 5
    ##    term                estimate std.error statistic   p.value
    ##    <chr>                  <dbl>     <dbl>     <dbl>     <dbl>
    ##  1 housing_burdenTRUE    0.288    0.00471     61.1  0        
    ##  2 povertyTRUE           0.113    0.00529     21.3  4.72e-100
    ##  3 low_incomeTRUE        0.111    0.00525     21.2  4.48e- 99
    ##  4 diabetesTRUE          0.101    0.00469     21.5  7.97e-102
    ##  5 (Intercept)           0.0625   0.00112     56.0  0        
    ##  6 unemploymentTRUE      0.0175   0.00441      3.98 6.98e-  5
    ##  7 energy_burdenTRUE    -0.0450   0.00463     -9.73 2.27e- 22
    ##  8 heart_diseaseTRUE    -0.0597   0.00433    -13.8  3.99e- 43
    ##  9 life_expectancyTRUE  -0.121    0.00429    -28.2  5.65e-174
    ## 10 asthmaTRUE           -0.146    0.00492    -29.7  3.33e-192

``` r
diabetes_fit %>% arrange(desc(estimate))
```

    ## # A tibble: 10 × 5
    ##    term                     estimate std.error statistic   p.value
    ##    <chr>                       <dbl>     <dbl>     <dbl>     <dbl>
    ##  1 heart_diseaseTRUE         0.269    0.00355      75.7  0        
    ##  2 energy_burdenTRUE         0.161    0.00391      41.1  0        
    ##  3 povertyTRUE               0.157    0.00450      34.8  5.08e-263
    ##  4 asthmaTRUE                0.127    0.00421      30.1  5.52e-198
    ##  5 life_expectancyTRUE       0.121    0.00366      33.0  2.41e-236
    ##  6 low_incomeTRUE            0.102    0.00449      22.8  1.31e-114
    ##  7 unemploymentTRUE          0.0861   0.00376      22.9  1.78e-115
    ##  8 linguistic_isolationTRUE  0.0737   0.00343      21.5  7.97e-102
    ##  9 (Intercept)               0.00474  0.000979      4.84 1.30e-  6
    ## 10 housing_burdenTRUE       -0.00587  0.00415      -1.42 1.57e-  1

``` r
poverty_fit %>% arrange(desc(estimate))
```

    ## # A tibble: 10 × 5
    ##    term                     estimate std.error statistic   p.value
    ##    <chr>                       <dbl>     <dbl>     <dbl>     <dbl>
    ##  1 low_incomeTRUE            0.292    0.00382      76.5  0        
    ##  2 asthmaTRUE                0.178    0.00369      48.4  0        
    ##  3 diabetesTRUE              0.123    0.00353      34.8  5.08e-263
    ##  4 unemploymentTRUE          0.0956   0.00332      28.8  6.96e-181
    ##  5 housing_burdenTRUE        0.0710   0.00366      19.4  2.70e- 83
    ##  6 linguistic_isolationTRUE  0.0647   0.00304      21.3  4.72e-100
    ##  7 energy_burdenTRUE         0.0579   0.00350      16.5  2.49e- 61
    ##  8 heart_diseaseTRUE         0.0371   0.00329      11.3  1.44e- 29
    ##  9 life_expectancyTRUE       0.0350   0.00327      10.7  8.64e- 27
    ## 10 (Intercept)              -0.00384  0.000868     -4.42 9.84e-  6

``` r
housing_burden_fit %>% arrange(desc(estimate))
```

    ## # A tibble: 10 × 5
    ##    term                     estimate std.error statistic   p.value
    ##    <chr>                       <dbl>     <dbl>     <dbl>     <dbl>
    ##  1 low_incomeTRUE            0.322    0.00418      77.0  0        
    ##  2 linguistic_isolationTRUE  0.198    0.00325      61.1  0        
    ##  3 asthmaTRUE                0.129    0.00408      31.6  1.67e-217
    ##  4 povertyTRUE               0.0852   0.00440      19.4  2.70e- 83
    ##  5 unemploymentTRUE          0.0491   0.00366      13.4  5.14e- 41
    ##  6 life_expectancyTRUE       0.0254   0.00358       7.09 1.33e- 12
    ##  7 energy_burdenTRUE         0.0217   0.00384       5.65 1.60e-  8
    ##  8 (Intercept)               0.0113   0.000950     11.9  1.96e- 32
    ##  9 diabetesTRUE             -0.00553  0.00391      -1.42 1.57e-  1
    ## 10 heart_diseaseTRUE        -0.0888   0.00359     -24.8  1.04e-134

``` r
unemployment_fit %>% arrange(desc(estimate))
```

    ## # A tibble: 10 × 5
    ##    term                     estimate std.error statistic   p.value
    ##    <chr>                       <dbl>     <dbl>     <dbl>     <dbl>
    ##  1 asthmaTRUE                 0.156    0.00448     34.7  5.60e-262
    ##  2 povertyTRUE                0.139    0.00481     28.8  6.96e-181
    ##  3 diabetesTRUE               0.0979   0.00428     22.9  1.78e-115
    ##  4 low_incomeTRUE             0.0943   0.00479     19.7  5.50e- 86
    ##  5 energy_burdenTRUE          0.0797   0.00421     18.9  1.35e- 79
    ##  6 life_expectancyTRUE        0.0636   0.00393     16.2  8.85e- 59
    ##  7 housing_burdenTRUE         0.0593   0.00442     13.4  5.14e- 41
    ##  8 heart_diseaseTRUE          0.0249   0.00396      6.29 3.22e- 10
    ##  9 (Intercept)                0.0185   0.00104     17.8  2.09e- 70
    ## 10 linguistic_isolationTRUE   0.0146   0.00367      3.98 6.98e-  5

``` r
asthma_fit %>% arrange(desc(estimate))
```

    ## # A tibble: 10 × 5
    ##    term                     estimate std.error statistic   p.value
    ##    <chr>                       <dbl>     <dbl>     <dbl>     <dbl>
    ##  1 povertyTRUE                0.205   0.00424      48.4  0        
    ##  2 life_expectancyTRUE        0.160   0.00345      46.6  0        
    ##  3 low_incomeTRUE             0.160   0.00423      37.9  4.50e-311
    ##  4 energy_burdenTRUE          0.154   0.00371      41.5  0        
    ##  5 housing_burdenTRUE         0.124   0.00391      31.6  1.67e-217
    ##  6 unemploymentTRUE           0.123   0.00355      34.7  5.60e-262
    ##  7 diabetesTRUE               0.114   0.00380      30.1  5.52e-198
    ##  8 (Intercept)                0.0118  0.000929     12.7  3.69e- 37
    ##  9 heart_diseaseTRUE         -0.0188  0.00353      -5.34 9.45e-  8
    ## 10 linguistic_isolationTRUE  -0.0964  0.00325     -29.7  3.33e-192

``` r
low_income_fit %>% arrange(desc(estimate))
```

    ## # A tibble: 10 × 5
    ##    term                     estimate std.error statistic   p.value
    ##    <chr>                       <dbl>     <dbl>     <dbl>     <dbl>
    ##  1 povertyTRUE               0.297    0.00388      76.5  0        
    ##  2 housing_burdenTRUE        0.273    0.00354      77.0  0        
    ##  3 asthmaTRUE                0.142    0.00375      37.9  4.50e-311
    ##  4 diabetesTRUE              0.0817   0.00358      22.8  1.31e-114
    ##  5 unemploymentTRUE          0.0662   0.00336      19.7  5.50e- 86
    ##  6 energy_burdenTRUE         0.0656   0.00353      18.6  7.36e- 77
    ##  7 linguistic_isolationTRUE  0.0649   0.00307      21.2  4.48e- 99
    ##  8 life_expectancyTRUE       0.0604   0.00329      18.4  4.57e- 75
    ##  9 heart_diseaseTRUE         0.0337   0.00332      10.2  3.06e- 24
    ## 10 (Intercept)              -0.00139  0.000875     -1.59 1.12e-  1

``` r
energy_burden_fit %>% arrange(desc(estimate))
```

    ## # A tibble: 10 × 5
    ##    term                     estimate std.error statistic   p.value
    ##    <chr>                       <dbl>     <dbl>     <dbl>     <dbl>
    ##  1 asthmaTRUE                 0.176   0.00425      41.5  0        
    ##  2 diabetesTRUE               0.166   0.00404      41.1  0        
    ##  3 heart_diseaseTRUE          0.161   0.00372      43.3  0        
    ##  4 life_expectancyTRUE        0.0893  0.00374      23.9  1.34e-125
    ##  5 low_incomeTRUE             0.0849  0.00457      18.6  7.36e- 77
    ##  6 povertyTRUE                0.0762  0.00461      16.5  2.49e- 61
    ##  7 unemploymentTRUE           0.0724  0.00383      18.9  1.35e- 79
    ##  8 housing_burdenTRUE         0.0238  0.00422       5.65 1.60e-  8
    ##  9 (Intercept)                0.0124  0.000994     12.5  6.58e- 36
    ## 10 linguistic_isolationTRUE  -0.0341  0.00350      -9.73 2.27e- 22

``` r
life_expectancy_fit %>% arrange(desc(estimate))
```

    ## # A tibble: 10 × 5
    ##    term                     estimate std.error statistic   p.value
    ##    <chr>                       <dbl>     <dbl>     <dbl>     <dbl>
    ##  1 asthmaTRUE                 0.212    0.00455     46.6  0        
    ##  2 diabetesTRUE               0.144    0.00435     33.0  2.41e-236
    ##  3 heart_diseaseTRUE          0.115    0.00402     28.6  9.16e-179
    ##  4 energy_burdenTRUE          0.103    0.00430     23.9  1.34e-125
    ##  5 low_incomeTRUE             0.0900   0.00490     18.4  4.57e- 75
    ##  6 unemploymentTRUE           0.0665   0.00411     16.2  8.85e- 59
    ##  7 povertyTRUE                0.0531   0.00495     10.7  8.64e- 27
    ##  8 housing_burdenTRUE         0.0321   0.00452      7.09 1.33e- 12
    ##  9 (Intercept)                0.0282   0.00106     26.6  1.33e-154
    ## 10 linguistic_isolationTRUE  -0.105    0.00373    -28.2  5.65e-174

``` r
heart_disease_fit %>% arrange(desc(estimate))
```

    ## # A tibble: 10 × 5
    ##    term                     estimate std.error statistic   p.value
    ##    <chr>                       <dbl>     <dbl>     <dbl>     <dbl>
    ##  1 diabetesTRUE               0.316    0.00418     75.7  0        
    ##  2 energy_burdenTRUE          0.183    0.00423     43.3  0        
    ##  3 life_expectancyTRUE        0.114    0.00398     28.6  9.16e-179
    ##  4 povertyTRUE                0.0556   0.00492     11.3  1.44e- 29
    ##  5 low_incomeTRUE             0.0496   0.00488     10.2  3.06e- 24
    ##  6 (Intercept)                0.0323   0.00105     30.6  1.08e-204
    ##  7 unemploymentTRUE           0.0257   0.00409      6.29 3.22e- 10
    ##  8 asthmaTRUE                -0.0245   0.00460     -5.34 9.45e-  8
    ##  9 linguistic_isolationTRUE  -0.0514   0.00373    -13.8  3.99e- 43
    ## 10 housing_burdenTRUE        -0.111    0.00448    -24.8  1.04e-134

To see if this average actually meant anything, we fitted models to show
how much of an effect diabetes has on each criteria. Diabetes is a top
three predictor for poverty, unemployment, energy burden, life
expectancy, and heart disease.

## State

``` r
df_diab <-
  df_data %>%
  select(
    tract = `Census tract 2010 ID`,
    state = `State/Territory`,
    population = `Total population`,
    diabetes = `Diagnosed diabetes among adults aged greater than or equal to 18 years`
  ) %>%
  filter(population > 0, !is.na(diabetes)) %>%
  mutate(diabetes_pct = diabetes / 100)   # rate per 10000

## National population weighted average
national_avg <- weighted.mean(df_diab$diabetes_pct, df_diab$population)
national_avg
```

    ## [1] 10.53053

``` r
## State summary
df_state <-
  df_diab %>%
  group_by(state) %>%
  summarize(
    diabetes_pct = weighted.mean(diabetes_pct, population),
    n_tracts = n(),
    .groups = "drop"
  )

df_state %>% arrange(desc(diabetes_pct))
```

    ## # A tibble: 50 × 3
    ##    state          diabetes_pct n_tracts
    ##    <chr>                 <dbl>    <int>
    ##  1 West Virginia          13.8      484
    ##  2 Mississippi            13.3      658
    ##  3 Alabama                13.0     1175
    ##  4 Tennessee              12.5     1480
    ##  5 Kentucky               12.2     1106
    ##  6 Louisiana              12.2     1124
    ##  7 South Carolina         12.1     1089
    ##  8 Florida                12.0     4163
    ##  9 Arkansas               11.9      684
    ## 10 Ohio                   11.7     2940
    ## # ℹ 40 more rows

This is looking at which states have the highest percentage of county
tracts with diabetes. West Virginia, Missisippi, and Alabama have the
highest percentages, all around 13% of tracts with a high percentile of
diabetes, and Vermont, Utah, and Colorado have the lowest, around 7%.

``` r
df_state %>%
  ggplot(aes(reorder(state, diabetes_pct), diabetes_pct)) +
  geom_col() +
  geom_hline(yintercept = national_avg, linetype = "dashed") +
  coord_flip() +
  theme_common() +
  theme(
    aspect.ratio = NULL,              # lets the plot stretch to fill fig.height
    axis.text.y = element_text(size = 8)
  ) +
  labs(
    x = NULL,
    y = "Adults with diagnosed diabetes (%)",
    title = "Diagnosed diabetes by state",
    subtitle = "Dashed line = national average"
  )
```

![](final-report_files/figure-gfm/unnamed-chunk-5-1.png)<!-- -->

Here the percentage of tracts with diabetes are visualized and compared
to the national average - many of the states have percentages above the
national average.

## Travel barriers

``` r
df_trans <- df_data %>%
  rename(
    state = `State/Territory`,
    pop = `Total population`,
    low_income = `Is low income?`,
    n_criteria = `Total threshold criteria exceeded`,
    poverty       = `Adjusted percent of individuals below 200% Federal Poverty Line`,
    barriers_pct  = `DOT Travel Barriers Score (percentile)`,
    barriers_flag = `Greater than or equal to the 90th percentile for DOT transit barriers and is low income?`,
    traffic_pct   = `Traffic proximity and volume (percentile)`,
    diabetes      = `Diagnosed diabetes among adults aged greater than or equal to 18 years`,
    over_64       = `Percent age over 64`,
    unemployment  = `Unemployment (percent)`
  ) %>%
  filter(pop > 0) %>%
  mutate(diabetes = diabetes / 100,   # 70–4420 to 0.7–44.2% of adults
         poverty  = poverty * 100,    # 0–1 to 0–100
         over_64  = over_64 * 100)    # 0–1 to 0–100

df_trans %>%
  mutate(
    barrier_group = cut(barriers_pct, c(0, 25, 50, 75, 90, 100))
    ) %>%
  group_by(barrier_group) %>%
  summarize(avg_diabetes = mean(diabetes, na.rm = TRUE), tracts = n())
```

    ## # A tibble: 6 × 3
    ##   barrier_group avg_diabetes tracts
    ##   <fct>                <dbl>  <int>
    ## 1 (0,25]                9.23  18083
    ## 2 (25,50]              10.5   18083
    ## 3 (50,75]              11.7   18084
    ## 4 (75,90]              12.3   10850
    ## 5 (90,100]             13.0    6510
    ## 6 <NA>                  8.09   1780

``` r
model_trans <-
  glm(
    data = df_trans,
    diabetes ~ barriers_pct + poverty + over_64 + state,
    )
tidy(model_trans) %>%
  filter(!str_starts(term, "state"))
```

    ## # A tibble: 4 × 5
    ##   term         estimate std.error statistic p.value
    ##   <chr>           <dbl>     <dbl>     <dbl>   <dbl>
    ## 1 (Intercept)    4.64    0.0632        73.4       0
    ## 2 barriers_pct   0.0114  0.000274      41.4       0
    ## 3 poverty        0.150   0.000445     338.        0
    ## 4 over_64        0.173   0.000966     179.        0

Here we can see tested out some of the factors that might influence the
likelihood of diabetes. We thought that transportation barriers might
affect diabetes because people would have less access to hospitals,
poverty has been shown to increase the likelihood of diabetes, and many
older people have diabetes. We can see that none of them have a
particularly high effect on the likelihood of the percentile of diabetes
for a county tract being higher.

``` r
df_trans %>%
  filter(!is.na(barriers_pct), !is.na(diabetes), !is.na(poverty)) %>%
  mutate(barrier_bin   = round(barriers_pct, -1), # Rounds to the nearest 10
         poverty_group = cut_number(poverty, 3,
                                labels = c("Low poverty", "Middle", "High poverty"))) %>% #Split into three groups
  group_by(poverty_group, barrier_bin) %>%
  summarize(avg_diabetes = mean(diabetes), .groups = "drop") %>%
  ggplot(aes(barrier_bin, avg_diabetes, colour = poverty_group)) +
  geom_line() +
  geom_point() +
  theme_common() +
  labs(x = "Travel barriers (percentile bin)",
       y = "Average % of adults with diabetes",
       color = NULL,
       title = "Diabetes rises with travel barriers")
```

![](final-report_files/figure-gfm/visual-1.png)<!-- -->

``` r
df_trans %>%
  filter(!is.na(barriers_pct), !is.na(diabetes), !is.na(poverty)) %>%
  mutate(barrier_bin   = round(barriers_pct, -1), # Rounds to the nearest 10
         poverty_group = cut_number(poverty, 2,
                                labels = c("Low poverty", "High poverty"))) %>% #Split into two groups
  group_by(poverty_group, barrier_bin) %>%
  summarize(avg_diabetes = mean(diabetes), .groups = "drop") %>%
  ggplot(aes(barrier_bin, avg_diabetes, colour = poverty_group)) +
  geom_line() +
  geom_point() +
  labs(x = "Travel barriers (percentile bin)",
       y = "Average % of adults with diabetes",
       color = NULL,
       title = "Diabetes rises with travel barriers at every poverty level") +
  theme_common()
```

![](final-report_files/figure-gfm/visual-2.png)<!-- -->

To see if the effect of travel barriers is dependent on poverty level,
we tried splitting poverty level into different levels. Although
percentile of travel barrier have more of an effect on tracts with
higher poverty, we see that it affects every poverty level.

# Uncertainty

How reputable is the source? How well-documented are their
data-collection procedures? What potential errors might be in the data?
What factors could contribute to missingness in the data? The CEJST
dataset is built from the White House Council of Environmental Quality.
Being a federal product gives credibility for the source, and the
diabetes data specifically comes from CDC PLACES and BRFSS phone surveys
across the US in disadvantaged communities. Given that the BRFSS surveys
are done over the phone some data could be missing as people are not
picking up their phone and declining the survey, as phone numbers are
changed or lost, and in some areas not accessible.

How were the data collected? Is it a random sample? A non-random sample?
A full population? As mentioned above, the data is from CEJST but is
archived by independent collation. We gathered our data from Public
Environmental Data-Partners. The data is a census, meaning that it’s the
full population. This means we don’t have to worry about uncertainty in
our data. We might have to worry about collection error, but one of our
assumptions is that there are no errors in the data collection.

To the extent possible, report all estimates with confidence /
prediction / tolerance intervals. If not possible, clearly explain why
it is not possible to provide intervals and document what sources of
uncertainty are not quantified.

- Diabetes - From the CDC report on diabetes. 95% confidence interval.
  <https://usdss.cdc.gov/diabetes/report.html>)
- Transportation barriers - from the Department of Transportation
  (DOT)’s USDOT Transportation Disadvantaged Communities April 2022. It
  is a composite index and only a national percentile so no confidence
  interval or margin of error is reported for it. Some of it carries
  over from the ACS survey meaning there is some sampling error.
- Poverty - From American Community Survey (ACS) 90% confidence interval
  (<https://www.census.gov/content/dam/Census/library/publications/2018/acs/acs_general_handbook_2018_ch07.pdf>)
- Census data - 90% confidence interval
- Low Median Income - 90% confidence interval
- Asthma - From the CDC report on asthma through BRFSS. 95% confidence
  interval. (<https://www.cdc.gov/asthma/brfss/02/current/current.pdf>)
- Energy burden - 90% confidence interval
- Life expectancy - 95% confidence interval
  <https://www.cdc.gov/nchs/data/series/sr_02/sr02_181.pdf>
- Unemployment - 90% confidence interval
- Housing burden - 90% confidence interval
- Heart disease - 95% confidence interval
- Linguistic isolation - 90% confidence interval

Since all of these sources of data have 90-95% confidence intervals, we
believe this is about the level of confidence we can have in our
findings as well. For all of the fitted models, since our sample size is
so big, the p values are not that meaningful.
