# Final-Portfolio
---
title: "Analyst Portfolio"
format: pdf
author: "Maris Evans"
date: 5/6/2026
format: pdf
editor: visual
---
Problem set 2: This section focuses on the [Upsala Conflict Data Program]([url](https://ucdp.uu.se)). This data measures multiple variable on the onset of violent conflict by both
country and year. I focused on the variables that measured onset of war, and onset of minor conflict, and analyzed the variables aross year
```{r}
#| label: setup
#| message: false
#| warning: false

library(tidyverse)
```

## Load and Transform Data

```{r}
#| label: load-data

setwd("~/Desktop/MAIPCR/Data analysis")
ucdp <- read_csv("ucdp.csv")

ucdp_wide <- ucdp |>
  mutate(value = 1) |>              
  pivot_wider(
    names_from = intensity_level,
    values_from = value,
    values_fill = 0)

ucdp_intesnity <- ucdp_wide |>
  rename(war = `1`,
         minor = `2`) |>
  select(year, war, minor)

ucdp_graph_instensity <- ucdp_intesnity |>
  group_by(year) %>%
  summarise(war_avg = mean(war, na.rm = TRUE),
            minor_avg = mean(minor, na.rm = TRUE))
```

## Conflict Intensity Over Time

```{r}
#| label: fig-conflict-intensity
#| fig-cap: "Average conflict intensity type by year from 1945 to 2016"

ggplot(ucdp_graph_instensity, aes(x = year)) +
  geom_line(aes(y = war_avg, color = "War Occurence"), size = 1) +
  geom_line(aes(y = minor_avg, color = "Minor Conflict Occurence"), size = 1) +
  labs(
    title = "Conflict Intensity Types Over Time",
    x = "Year",
    y = "Average by Year",
    color = "Conflict Intensity"
  ) +
  scale_color_manual(values = c("War Occurence" = "darkblue",
                                "Minor Conflict Occurence" = "violet")) +
  theme(
    axis.text = element_text(face = 'bold'),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(color = 'white'),
    legend.position = 'bottom',
    plot.background = element_rect(fill = 'lightblue')
  ) +
  scale_x_continuous(
    limits = c(1945, 2016),
    breaks = seq(1950, 2010, 10)) +
  scale_y_continuous(
    limits = c(0, 1),
    breaks = seq(0, 1, 0.1))
```


Problem set 4: In this section, I analyzed the Arab Barometer data. This data is a compilation of survey data from countries across the Arab world based on a particular year. Many
Arab countries are not included. I foncused specifically of the survey responses on trust in institutions, and compared and contrasted the results across 
countries. The results showed a significant lack of trust in institutions across the Arab world.
```{r}
#| label: setup
#| include: false

library(dplyr)
library(haven)
library(tidyverse)
library(ggplot2)
```

```{r}
#| label: load-data
#| include: false

setwd("~/Desktop/MAIPCR/Data analysis")
AB <- read_csv('AB.csv')
```

```{r}
#| label: clean-data
#| include: false

country_name <- AB |>
  mutate(
    country = 
      case_when(
        COUNTRY == 7 ~ "Iraq",
        COUNTRY == 8 ~ "Jordan",
        COUNTRY == 9 ~ "Kuwait",
        COUNTRY == 10 ~ "Lebanon",
        COUNTRY == 12 ~ "Mauritania",
        COUNTRY == 13 ~ "Morocco",
        COUNTRY == 15 ~ "Palestine",
        COUNTRY == 21 ~ "Tunisia"),
    household = Q1014C,
    gender = Q1002,
    most_important_challenge = Q2061A,
    num_adults = Q1014D,
    economic_issue = Q262,
    challenge_kuwait = Q2061A_KUW,
    num_children = Q1014E,
    opinion_economic = Q101,
    economic_future = Q102,
    economic_gaps = Q114,
    what_should_govt_focus_on = Q118_1,
    govt_spending_priority = Q118_1,
    govt_spending_priority_2 = Q123B,
    spending_priority_kuwait = Q123_KUW,
    trust_in_government = Q201A_1,
    trust_in_courts = Q201A_2,
    trust_in_parliament = Q201A_3,
    trust_in_army = Q201B_6,
    trust_in_police = Q201B_4,
    Palestine_trust_in_PA = Q201A_41_WB,
    Palestina_trust_in_hamas = Q201A_41_GAZA,
    trust_in_cso = Q201A_7,
    trust_in_pres = Q201A_31B,
    trust_in_pm = Q201A_31C,
    trust_in_religious_leaders = Q201B_13,
    trust_in_tribal_leaders = Q201B_15,
    biggest_issue = Q2061A,
    age = Q1001,
    vote = Q301A,
    eval_election = Q303A,
    .before = 1)

country_name <- country_name |>
  mutate(across(where(is.numeric), ~ if_else(. > 90, NA, .)))
```

## Trust in Government

```{r}
#| label: fig-government
#| fig-cap: "Average trust in government by country"
#| echo: false
#| warning: false

country_avg_government <- country_name |>
  group_by(country) |>
  summarise(mean_trust_govt = mean(trust_in_government, na.rm = TRUE)) |>
  filter(country != "Kuwait")

ggplot(country_avg_government, aes(x = reorder(country, -mean_trust_govt), y = 5 - mean_trust_govt)) +
  geom_bar(stat = "identity", fill = "maroon", color = "black") +
  scale_y_continuous(
    breaks = 1:4, 
    labels = c("No trust at all", "Not a lot of trust",
               "Quite a lot of trust", "A great deal of trust")) +
  coord_cartesian(ylim = c(0, 4)) +
  labs(
    title = "How much trust do you have in Government",
    subtitle = "Survey data from the 2024 Arab Barometer",
    y = "Trust in Government",
    x = "Country") +
  theme(text = element_text(family = "serif"))
```

## Trust in Parliament

```{r}
#| label: fig-parliament
#| fig-cap: "Average trust in parliament by country"
#| echo: false
#| warning: false

country_avg_parliament <- country_name |>
  group_by(country) |>
  summarise(mean_trust_parliament = mean(trust_in_parliament, na.rm = TRUE)) |>
  filter(!country %in% c("Kuwait", "Palestine"))

ggplot(country_avg_parliament, aes(x = reorder(country, -mean_trust_parliament), y = 5 - mean_trust_parliament)) +
  geom_bar(stat = "identity", fill = "lavender", color = "black") +
  scale_y_continuous(
    breaks = 1:4, 
    labels = c("No trust at all", "Not a lot of trust",
               "Quite a lot of trust", "A great deal of trust")) +
  coord_cartesian(ylim = c(0, 4)) +
  labs(
    title = "How much trust do you have in Parliament",
    subtitle = "Survey data from the 2024 Arab Barometer",
    y = "Trust in Parliament",
    x = "Country") +
  theme(text = element_text(family = "serif"))
```

## Trust in Courts

```{r}
#| label: fig-courts
#| fig-cap: "Average trust in courts by country"
#| echo: false
#| warning: false

country_avg_courts <- country_name |>
  group_by(country) |>
  summarise(mean_trust_courts = mean(trust_in_courts, na.rm = TRUE)) |>
  filter(country != "Kuwait")

ggplot(country_avg_courts, aes(x = reorder(country, -mean_trust_courts), y = 5 - mean_trust_courts)) +
  geom_bar(stat = "identity", fill = "hotpink3", color = "black") +
  scale_y_continuous(
    breaks = 1:4, 
    labels = c("No trust at all", "Not a lot of trust",
               "Quite a lot of trust", "A great deal of trust")) +
  coord_cartesian(ylim = c(0, 4)) +
  labs(
    title = "How much trust do you have in the Courts",
    subtitle = "Survey data from the 2024 Arab Barometer",
    y = "Trust in Courts",
    x = "Country") +
  theme(text = element_text(family = "serif"))
```

## Trust in the Army

```{r}
#| label: fig-army
#| fig-cap: "Average trust in the army by country"
#| echo: false
#| warning: false

country_avg_army <- country_name |>
  group_by(country) |>
  summarise(mean_trust_army = mean(trust_in_army, na.rm = TRUE)) |>
  filter(country != "Kuwait")

ggplot(country_avg_army, aes(x = reorder(country, -mean_trust_army), y = 5 - mean_trust_army)) +
  geom_bar(stat = "identity", fill = "tomato", color = "black") +
  scale_y_continuous(
    breaks = 1:4, 
    labels = c("No trust at all", "Not a lot of trust",
               "Quite a lot of trust", "A great deal of trust")) +
  coord_cartesian(ylim = c(0, 4)) +
  labs(
    title = "How much trust do you have in the Army",
    subtitle = "Survey data from the 2024 Arab Barometer",
    y = "Trust in Army",
    x = "Country") +
  theme(text = element_text(family = "serif"))
```

## Trust in Police

```{r}
#| label: fig-police
#| fig-cap: "Average trust in police by country"
#| echo: false
#| warning: false

country_avg_police <- country_name |>
  group_by(country) |>
  summarise(mean_trust_police = mean(trust_in_police, na.rm = TRUE)) |>
  filter(country != "Kuwait")

ggplot(country_avg_police, aes(x = reorder(country, -mean_trust_police), y = 5 - mean_trust_police)) +
  geom_bar(stat = "identity", fill = "salmon2", color = "black") +
  scale_y_continuous(
    breaks = 1:4, 
    labels = c("No trust at all", "Not a lot of trust",
               "Quite a lot of trust", "A great deal of trust")) +
  coord_cartesian(ylim = c(0, 4)) +
  labs(
    title = "How much trust do you have in the Police",
    subtitle = "Survey data from the 2024 Arab Barometer",
    y = "Trust in Police",
    x = "Country") +
  theme(text = element_text(family = "serif"))
```

## Trust in Civil Society

```{r}
#| label: fig-cso
#| fig-cap: "Average trust in civil society organizations by country"
#| echo: false
#| warning: false

country_avg_cso <- country_name |>
  group_by(country) |>
  summarise(mean_trust_cso = mean(trust_in_cso, na.rm = TRUE)) |>
  filter(country != "Kuwait")

ggplot(country_avg_cso, aes(x = reorder(country, -mean_trust_cso), y = 5 - mean_trust_cso)) +
  geom_bar(stat = "identity", fill = "tomato4", color = "black") +
  scale_y_continuous(
    breaks = 1:4, 
    labels = c("No trust at all", "Not a lot of trust",
               "Quite a lot of trust", "A great deal of trust")) +
  coord_cartesian(ylim = c(0, 4)) +
  labs(
    title = "How much trust do you have in Civil Society Organizations",
    subtitle = "Survey data from the 2024 Arab Barometer",
    y = "Trust in Civil Society",
    x = "Country") +
  theme(text = element_text(family = "serif"))
```

## Trust in the Prime Minister

```{r}
#| label: fig-pm
#| fig-cap: "Average trust in the prime minister by country"
#| echo: false
#| warning: false

country_avg_pm <- country_name |>
  group_by(country) |>
  summarise(mean_trust_pm = mean(trust_in_pm, na.rm = TRUE)) |>
  filter(!country %in% c("Palestine", "Tunisia", "Kuwait"))

ggplot(country_avg_pm, aes(x = reorder(country, -mean_trust_pm), y = 5 - mean_trust_pm)) +
  geom_bar(stat = "identity", fill = "plum", color = "black") +
  scale_y_continuous(
    breaks = 1:4, 
    labels = c("No trust at all", "Not a lot of trust",
               "Quite a lot of trust", "A great deal of trust")) +
  coord_cartesian(ylim = c(0, 4)) +
  labs(
    title = "How much trust do you have in the Prime Minister",
    subtitle = "Survey data from the 2024 Arab Barometer",
    y = "Trust in the Prime Minister",
    x = "Country") +
  theme(text = element_text(family = "serif"))
```

## Trust in the President

```{r}
#| label: fig-president
#| fig-cap: "Average trust in the president by country"
#| echo: false
#| warning: false

country_avg_president <- country_name |>
  group_by(country) |>
  summarise(mean_trust_president = mean(trust_in_pres, na.rm = TRUE)) |>
  filter(!country %in% c("Morocco", "Jordan", "Kuwait"))

ggplot(country_avg_president, aes(x = reorder(country, -mean_trust_president), y = 5 - mean_trust_president)) +
  geom_bar(stat = "identity", fill = "coral3", color = "black") +
  scale_y_continuous(
    breaks = 1:4, 
    labels = c("No trust at all", "Not a lot of trust",
               "Quite a lot of trust", "A great deal of trust")) +
  coord_cartesian(ylim = c(0, 4)) +
  labs(
    title = "How much trust do you have in the President",
    subtitle = "Survey data from the 2024 Arab Barometer",
    y = "Trust in the President",
    x = "Country") +
  theme(text = element_text(family = "serif"))
```

## Trust in Religious Leaders

```{r}
#| label: fig-rl
#| fig-cap: "Average trust in religious leaders by country"
#| echo: false
#| warning: false

country_avg_rl <- country_name |>
  group_by(country) |>
  summarise(mean_trust_rl = mean(trust_in_religious_leaders, na.rm = TRUE)) |>
  filter(country != "Kuwait")

ggplot(country_avg_rl, aes(x = reorder(country, -mean_trust_rl), y = 5 - mean_trust_rl)) +
  geom_bar(stat = "identity", fill = "darkred", color = "black") +
  scale_y_continuous(
    breaks = 1:4, 
    labels = c("No trust at all", "Not a lot of trust",
               "Quite a lot of trust", "A great deal of trust")) +
  coord_cartesian(ylim = c(0, 4)) +
  labs(
    title = "How much trust do you have in Religious Leaders",
    subtitle = "Survey data from the 2024 Arab Barometer",
    y = "Trust in Religious Leaders",
    x = "Country") +
  theme(text = element_text(family = "serif"))
```

## Comparative Institutional Trust

```{r}
#| label: fig-comparative
#| fig-cap: "Average institutional trust across Arab countries"
#| echo: false
#| warning: false

comparative_ab <- country_name |>
  group_by(country) |>
  summarise(avg_government = mean(trust_in_government, na.rm = TRUE),
            avg_parliament = mean(trust_in_parliament, na.rm = TRUE),
            avg_courts = mean(trust_in_courts, na.rm = TRUE),
            avg_army = mean(trust_in_army, na.rm = TRUE),
            avg_police = mean(trust_in_police, na.rm = TRUE),
            avg_cso = mean(trust_in_cso, na.rm = TRUE),
            avg_pm = mean(trust_in_pm, na.rm = TRUE),
            avg_president = mean(trust_in_pres, na.rm = TRUE),
            avg_rl = mean(trust_in_religious_leaders, na.rm = TRUE)) |>
  filter(country != "Kuwait") |>
  pivot_longer(cols = c(avg_government, avg_parliament, avg_courts, avg_army,
                        avg_police, avg_cso, avg_pm, avg_president, avg_rl),
               names_to = "institutions",
               values_to = "value") |>
  mutate(value = 5 - value)

ggplot(comparative_ab, aes(x = institutions, y = value, color = country, group = country)) +
  geom_line(data = comparative_ab %>% filter(!is.na(value)), na.rm = TRUE) +
  geom_point(size = 3, na.rm = TRUE) +
  scale_y_continuous(
    breaks = 1:4,
    labels = c("No trust at all", "Not a lot of trust",
               "Quite a lot of trust", "A great deal of trust")) +
  coord_cartesian(ylim = c(1, 4)) +
  scale_x_discrete(
    labels = c("avg_army" = "Army",
               "avg_courts" = "Courts",
               "avg_cso" = "Civil Society",
               "avg_government" = "Government",
               "avg_parliament" = "Parliament",
               "avg_pm" = "Prime Minister",
               "avg_police" = "Police",
               "avg_president" = "President",
               "avg_rl" = "Religious Leaders")) +
  labs(title = "Averages Institutional Trust by Arab Country",
       subtitle = "per the Arab Barometer data",
       x = "Institutions",
       y = "Average Trust by Country") +
  theme_minimal() +
  theme(text = element_text(family = "serif"),
        axis.text.x = element_text(angle = 45, hjust = 1))
```

Self containing chunk of code: examining GDP per capita across continents

This self contained code chunk examines the Gapminder data on gdp capita for countries in Africa. The result is presented in choropleth map of Africa, 
with darker green countries having higher gdp per capita, and light green countries having lower GDP per capita.

After I loaded the data, I filtered it down to just African countries. Then I calculated the average GDP per capita by country. I renamed three country 
names that differ between the Gapminder and maps package naming conventions. Then I joined the data with geographic coordinates. I pulled the geographic 
boundary data is then pulled from map_data("world"), filtered to African countries, and merged with the GDP averages via left_join().

Then I used ggplot 2 to render a map of Africa using the geom_polygon function. I colored the countries according to their average gdp per capita.
The dark green countries had a high average gdp per capita, while the lighter countries had a lower gdo oer capita. Several countries were missing data.

```{r}
#| label: setup
#| message: false
#| warning: false

library(tidyverse)
library(maps)
```

## Loading the Data

```{r}
#| label: load-data

df <- gapminder::gapminder
```


## Mapping Average GDP per Capita in Africa

```{r}
#| label: africa-data

df_africa <- df[df$continent == 'Africa', ]

africa_gdp <- df_africa |>
  group_by(country) |>
  summarise(avg_gdp = mean(gdpPercap, na.rm = TRUE))
```

```{r}
#| label: africa-map-data

africa_map <- africa_gdp |>
  filter(country %in% africa_gdp$country)

africa_gdp <- africa_gdp |>
  mutate(country = recode(country,
    "Congo, Dem. Rep." = "Democratic Republic of the Congo",
    "Congo, Rep."      = "Republic of Congo",
    "Cote d'Ivoire"    = "Ivory Coast"
  ))

africa_map <- map_data("world") |>
  filter(region %in% africa_gdp$country) |>
  left_join(africa_gdp, by = c("region" = "country"))
```

```{r}
#| label: fig-africa-gdp
#| fig-cap: "Average GDP per capita across African countries using Gapminder data"
#| warning: false

ggplot(africa_map, aes(x = long, y = lat, group = group, fill = avg_gdp)) +
  geom_polygon(color = "white", linewidth = 0.3) +
  scale_fill_gradient(
    low  = "lightyellow",
    high = "darkgreen",
    name = "Avg GDP\nper Capita"
  ) +
  labs(
    title    = "Average GDP per Capita in Africa",
    subtitle = "Gapminder data",
    x = NULL,
    y = NULL
  ) +
  theme_minimal() +
  theme(
    axis.text  = element_blank(),
    axis.ticks = element_blank()
  )
```
