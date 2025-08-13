library(tidyverse)
library(lubridate)
library(glue)
library(scales)
library(showtext)
library(ggtext)

# You can download the data here: https://www.drought.gov/states/Wisconsin

drought <- read_csv("data/SPI-milwaukee-county-wi.csv")
names(drought) <- str_to_lower(names(drought))

# Clean data to make it long, get usable dates

long <- drought |>
  filter(`-9` != 100) |>
  mutate(good_date = ymd(str_sub(date, 3, 10))) |>
  pivot_longer(cols = c(3:13), names_to = "cat") |>
  select(-c(1:2)) |>
  filter(cat != "-9") |>
  mutate(
    cat = factor(cat, levels = c(glue("d{4:0}"), glue("w{0:4}"))),
    year = year(good_date),
    month = month(good_date)
  )


# Set colors

c_neg <- c(
  "#730000",
  "#E60000",
  "#FFAA00",
  "#FCD37F",
  "#FFFF00",
  "#AAFF55",
  "#01FFFF",
  "#00AAFF",
  "#0000FF",
  "#0000AA"
)

# Load fonts

# font_add_google("Atkinson Hyperlegible", "fo")
# font_add_google("K2D", "fo")
# showtext_auto()

long |>
  filter(good_date >= ymd("1975-07-01")) |>
  ggplot(aes(x = 1, y = value, fill = cat)) +
  geom_col(position = "identity") +
  scale_x_continuous(expand = expansion(add = c(0, 0))) +
  scale_y_continuous(expand = expansion(add = c(0, 0))) +
  scale_fill_manual(values = c_neg) +
  facet_grid(month ~ year, switch = "y") +
  theme_void() +
  theme(panel.spacing = unit(0, "pt"), legend.position = "none")

ggsave(filename = "imgs/wide_facets.png", w = 10, h = 3)
