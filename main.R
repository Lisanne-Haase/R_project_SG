.libPaths("C:/Users/lisan/AppData/Local/R/win-library/4.5")


library(readr)
library(dplyr)
library(ggplot2)

# Load IHME life expectancy data
life_ihme <- read_csv("countries-etc-datapoints/ddf--datapoints--life_expectancy_at_birth_data_from_ihme--by--geo--time.csv") %>%
  rename(country = geo, year = time, lifeExp = life_expectancy_at_birth_data_from_ihme)

# Load country metadata with continent info
countries <- read_csv("ddf--entities--geo--country.csv") %>%
  select(country, continent = world_4region)

# Join life expectancy with continent info
df <- life_ihme %>%
  left_join(countries, by = "country") %>%
  filter(!is.na(continent))  # Keep only entries with continent info

# Summarize average life expectancy by continent and year
continent_summary <- df %>%
  group_by(continent, year) %>%
  summarize(avg_lifeExp = mean(lifeExp, na.rm = TRUE))

print(continent_summary)

# Load male and female data
life_female <- read_csv("countries-etc-datapoints/ddf--datapoints--life_expectancy_female--by--geo--time.csv") %>%
  rename(country = geo, year = time, lifeExp_female = life_expectancy_female)

life_male <- read_csv("countries-etc-datapoints/ddf--datapoints--life_expectancy_male--by--geo--time.csv") %>%
  rename(country = geo, year = time, lifeExp_male = life_expectancy_male)

# Join them together and then with continent info
df_gender <- life_female %>%
  inner_join(life_male, by = c("country", "year")) %>%
  left_join(countries, by = "country") %>%
  filter(!is.na(continent))

# Summarize average female and male life expectancy by country, continent and year
continent_gender_summary <- df_gender %>%
  group_by(country, continent, year) %>%
  summarize(
    avg_female_lifeExp = mean(lifeExp_female, na.rm = TRUE),
    avg_male_lifeExp = mean(lifeExp_male, na.rm = TRUE)
  )

print(continent_gender_summary)



# Suppose df has columns: continent, year, lifeExp (life expectancy)

ggplot(df, aes(x = year, y = lifeExp, color = continent)) +
  geom_line() +                     # Draw lines connecting data points
  labs(title = "Life Expectancy by Continent Over Time",
       x = "Year",
       y = "Life Expectancy") +
  theme_minimal()                   # A clean theme for the plot