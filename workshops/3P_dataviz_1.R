# Practice: Data Visualization 2
# Topic: Trends in Global Health Over Time
# Prof: Timothy Fraser

# In practice labs, you are asked to answer a series of questions about a dataset.
# You will need to analyze the dataset using specific tools introduced that week in the workshop, 
# as well as apply some skills learned cumulatively across the course of the class.

# In this lab, we're going to be visualizing data from the gapminder dataset.

# We're going to be analyzing trends in Global Health over Time.

#######################################################################
# Task 0: Load the dplyr, ggplot2, DBI, and RSQLite packages. 
#######################################################################

library(dplyr)
library(ggplot2)
library(DBI)
library(RSQLite)

#######################################################################
# Task 1: Connect to the gapminder sqlite database in `data/gapminder.sqlite`
#######################################################################

data = readr::read_csv("data/gapminder.csv")
data

db = dbConnect(drv = RSQLite::SQLite(), "data/gapminder.sqlite")

db %>% dbListTables()

db %>% tbl("gapminder")

db %>% tbl("gapminder") %>% filter(country == "United States")

db %>% tbl("gapminder") %>% filter(country == "United States") %>% arrange(desc(year))
db %>% tbl("gapminder") %>% filter(country == "United States") %>% arrange(desc(year)) %>%
  mutate(gdp =  gdpPercap * pop)

db %>% tbl("gapminder") %>% 
  filter(country == "United States") %>%
  arrange(desc(year)) %>%
  mutate(gdp =  gdpPercap * pop) %>%
  collect()

#db %>% tbl("gapminder") %>% filter(country == "United States") %>% collect()

data = db %>% tbl("gapminder") %>% collect()



dbDisconnect(db)



#######################################################################
# Task 2: Examine the variables in the gapminder dataset using glimpse().
#######################################################################
# How is this dataset structured? 
# What does a row refer to? What does a column refer to ?

glimpse(data)


#######################################################################
# Task 3: Investigate wealth and health over time.
#######################################################################

# 3A: How much has GDP per capita varied over time?
# - Please visualize the distribution of wealth over time.
# - Please label your plot, add a theme, and add colors.


db = dbConnect(RSQLite::SQLite(), "data/gapminder.sqlite")
data = db %>% tbl("gapminder") %>% collect()
dbDisconnect(db)
data


# scatterplot
# x, y, color
# x = year
# y = gdpPerCapita
# color = continent

ggplot() +
  geom_point(
    data = data,
    mapping = aes(x = year, y = gdpPercap, color = continent)) +
  theme_bw() +
  labs(
    x = "Year (1950-2010)", 
    y = "GDP per capita (USD)",
    color = "Continent",
    title = "Distribution of GDP per Capita Over Time"
    ) +
    coord_flip()


# 3B: How much has life expectancy varied over time?
# - Please visualize the distribution of life expectancy over time.
# - Please label your plot, add a theme, and add colors.

ggplot() +
  geom_point(
    data = data,
    mapping = aes(x = year, y = lifeExp, color = continent)) +
  theme_bw() +
  labs(
    x = "Year (1950-2010)", 
    y = "Life Expectancy (years)",
    color = "Continent",
    title = "Distribution of Life Expectancy Over Time"
  )+
  coord_flip()


# 3C: What change(s) over time do you observe?
# Both GDP per capita and life expectancy increase over time across continents, 
# but clear inequality between regions persists throughout the period.

# 3D: Which type of visualization did you use? 
# scatterplots
# - What's the benefit of using that method? 
# - What alternate methods might you use to visualize a distribution?
# Scatterplots are useful because they show individual country-year observations
# and make overall trends and differences across continents easy to see. 
# Alternative methods to visualize distributions include boxplots, histograms, 
# or density plots

#######################################################################
# Task 4: Investigate the relationship between wealth and life expectancy,
# taking into account time and continent
#######################################################################


# 4A: Make a high-quality visualization that achieves the goal stated above.
# - use facets
# - Use colors to describe a variable
# - Add labels and a theme
# - label your legend.
# - Hint: Scatterplot will be easiest.


ggplot() +
  geom_point(
    alpha = 0.5,
    data = data,
    mapping = aes(x = lifeExp, y = gdpPercap, color = continent)) +
  theme_bw() +
  facet_wrap(~year)
  labs(
    x = "Life Expectancy (years)",
    y = "GDP per capita (USD)",
    color = "Continent",
    title = "Wealth and Health Across Time and Continents"
  )
# 4B: How does the relationship between wealth and health vary 
# over time in these five different continents? Please discuss, 
# and summarize your thoughts in a few sentences.

# In all continents, higher life expectancy tends to be associated with 
# higher GDP per capita, and both increase over time. 
# However, substantial differences between continents persist, 
#with Africa remaining lower than Europe and the Americas.

  
# 4C: Reflect on your visualization.
# - What are its strengths?
# - What would you like to add to your visual if you could to make it clearer?
# - As a group, write a short list of your top 3 things you want to learn how to do next in ggplot.

# The plot clearly shows differences in wealth and life expectancy 
# across continents and over time. But The visualization is crowded, 
# so using a log scale or fewer facets could improve clarity.

# log scale
  ggplot() +
    geom_point(
      alpha = 0.5,
      data = data,
      mapping = aes(x = lifeExp, y = gdpPercap, color = continent)) +
    scale_y_log10() +
    theme_bw() +
    facet_wrap(~year) +
    labs(
      x = "Life Expectancy (years)",
      y = "GDP per capita (log scale)",
      color = "Continent",
      title = "Wealth and Health Across Time and Continents (Log Scale)"
    )
  
# trend lines
  ggplot() +
    geom_point(
      alpha = 0.4,
      data = data,
      mapping = aes(x = lifeExp, y = gdpPercap, color = continent)) +
    geom_smooth(
      data = data,
      mapping = aes(x = lifeExp, y = gdpPercap, color = continent),
      se = FALSE
    ) +
    theme_bw() +
    facet_wrap(~year) +
    labs(
      x = "Life Expectancy (years)",
      y = "GDP per capita (USD)",
      color = "Continent",
      title = "Wealth and Health Across Time and Continents with Trend Lines"
    )
  
  
# 4D: Prepare a short 2 paragraph summary to share with the class,
# describing what visual choices you made.
# (Plots >> Export >> Copy to Clipboard)

