TidyTuesday: Reported Treasure Finds
================
Nandita
2026-12-23

This week’s
[TidyTuesday](https://github.com/rfordatascience/tidytuesday/tree/main/data/2026/2026-12-22)
data covers reported treasure finds in England, Wales and Northern
Ireland. I look at three questions:

1.  How have finds changed in each country since 2012?
2.  Which areas are behind the growth?
3.  Did finds increase when the legal definition of treasure was widened
    in 2003?

## Data

``` r
treasure_raw <- read_csv("https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-12-22/treasure.csv")
```

- There is no data for 2009-2011, and 2025 is provisional. I use
  2012-2024 for recent trends and 1998-2008 for the 2003 law change.
- Some area names overlap, such as “Durham” and “Durham and Darlington”.
  The check below shows they are never both above zero in the same year,
  so finds are not double counted.

``` r
treasure_raw %>%
  filter(Area %in% c("Durham", "Durham and Darlington",
                     "Berkshire", "Berkshire & Reading",
                     "Lincolnshire, North", "Lincolnshire, North and North East")) %>%
  select(Area, Year, n) %>%
  pivot_wider(names_from = Area, values_from = n) %>%
  kable()
```

| Year | Berkshire | Berkshire & Reading | Durham | Durham and Darlington | Lincolnshire, North | Lincolnshire, North and North East |
|-----:|----------:|--------------------:|-------:|----------------------:|--------------------:|-----------------------------------:|
| 1998 |         0 |                   7 |      1 |                     0 |                   2 |                                  0 |
| 1999 |         0 |                   0 |      0 |                     0 |                   1 |                                  0 |
| 2000 |         0 |                   0 |      0 |                     0 |                   1 |                                  0 |
| 2001 |         0 |                   2 |      0 |                     0 |                   1 |                                  0 |
| 2002 |         0 |                   1 |      1 |                     0 |                   1 |                                  0 |
| 2003 |         0 |                   0 |      2 |                     0 |                   5 |                                  0 |
| 2004 |         0 |                   3 |      0 |                     0 |                   6 |                                  0 |
| 2005 |         0 |                   4 |      1 |                     0 |                   4 |                                  0 |
| 2006 |         0 |                   2 |      1 |                     0 |                   3 |                                  0 |
| 2007 |         0 |                   2 |      4 |                     0 |                   9 |                                  0 |
| 2008 |         0 |                   4 |      5 |                     0 |                   5 |                                  0 |
| 2012 |        12 |                   0 |      0 |                     1 |                   0 |                                  5 |
| 2013 |        15 |                   0 |      0 |                     2 |                   0 |                                 26 |
| 2014 |        16 |                   0 |      0 |                    10 |                   0 |                                  9 |
| 2015 |        11 |                   0 |      0 |                     6 |                   0 |                                  6 |
| 2016 |        10 |                   0 |      0 |                     2 |                   0 |                                 11 |
| 2017 |         3 |                   0 |      0 |                    10 |                   0 |                                 14 |
| 2018 |        11 |                   0 |      0 |                     8 |                   0 |                                 10 |
| 2019 |        11 |                   0 |      0 |                    11 |                   0 |                                 10 |
| 2020 |        11 |                   0 |      0 |                     7 |                   0 |                                  3 |
| 2021 |        12 |                   0 |      0 |                     3 |                   0 |                                  6 |
| 2022 |        19 |                   0 |      0 |                    10 |                   0 |                                  8 |
| 2023 |         9 |                   0 |      0 |                    13 |                   0 |                                  4 |
| 2024 |        17 |                   0 |      0 |                     9 |                   0 |                                  4 |
| 2025 |         7 |                   0 |      0 |                    11 |                   0 |                                  3 |

``` r
treasure <- treasure_raw %>%
  filter(Year %in% 2012:2024)
```

## Which areas have the most finds?

``` r
treasure_raw %>%
  group_by(Area) %>%
  summarise(total_finds = sum(n)) %>%
  slice_max(total_finds, n = 10) %>%
  kable()
```

| Area                  | total_finds |
|:----------------------|------------:|
| Norfolk               |        2268 |
| Suffolk               |        1396 |
| Essex                 |        1282 |
| Hampshire             |        1255 |
| Kent                  |        1171 |
| Lincolnshire          |        1147 |
| Yorkshire, North      |        1110 |
| Wiltshire and Swindon |         928 |
| Dorset                |         657 |
| Oxfordshire           |         623 |

Norfolk has the most reported finds across all available years, much
ahead of Suffolk.

## How have finds changed in each country?

``` r
country_year <- treasure %>%
  group_by(Country, Year) %>%
  summarise(total = sum(n), .groups = "drop")

ggplot(country_year, aes(Year, total)) +
  geom_line(colour = "#1F6F8B", linewidth = 0.9) +
  facet_wrap(~Country, scales = "free_y", ncol = 1) +
  scale_x_continuous(breaks = seq(2012, 2024, 2)) +
  labs(title = "Reported treasure finds by country, 2012-2024",
       subtitle = "Each panel has its own y-axis scale",
       x = NULL, y = "Total finds")
```

![](treasure_files/figure-gfm/country-trends-1.png)<!-- -->

Finds dropped in all three countries in 2020. Wales recovered in 2021,
while England and Northern Ireland did not pick up until 2022. Northern
Ireland has very few finds each year, so I leave it out of the next
section.

## Which areas are behind the growth?

The share of each country’s finds that comes from its top two areas:
Norfolk and Suffolk in England, and Powys and the Vale of Glamorgan in
Wales.

``` r
top2 <- treasure %>%
  filter(Country != "Northern Ireland", Area != "Unknown") %>%
  group_by(Country, Area) %>%
  summarise(total = sum(n), .groups = "drop") %>%
  group_by(Country) %>%
  slice_max(total, n = 2, with_ties = FALSE)

treasure %>%
  filter(Country != "Northern Ireland") %>%
  group_by(Country, Year) %>%
  summarise(share = 100 * sum(n[Area %in% top2$Area]) / sum(n),
            .groups = "drop") %>%
  ggplot(aes(Year, share, colour = Country)) +
  geom_line(linewidth = 1) +
  scale_x_continuous(breaks = seq(2012, 2024, 2)) +
  scale_colour_manual(values = c("England" = "#1F6F8B", "Wales" = "#C8553D")) +
  labs(title = "Share of national finds from the top two areas",
       x = NULL, y = "% of national finds", colour = NULL)
```

![](treasure_files/figure-gfm/top2-share-1.png)<!-- -->

The top two areas’ share has fallen in England and risen in Wales. The
Welsh line is jumpier because its yearly counts are small.

I compare each area’s average yearly finds in 2012-14 with 2022-24.
Using three-year averages stops one unusual year from driving the
result.

``` r
growth <- treasure %>%
  filter(Country != "Northern Ireland") %>%
  group_by(Country, Area) %>%
  summarise(start = mean(n[Year <= 2014]),
            end = mean(n[Year >= 2022]),
            change = end - start,
            .groups = "drop") %>%
  group_by(Country) %>%
  mutate(share = 100 * change / sum(change)) %>%
  ungroup()

top_growth <- growth %>%
  filter(Area != "Unknown") %>%
  group_by(Country) %>%
  slice_max(change, n = 5, with_ties = FALSE) %>%
  ungroup()

ggplot(top_growth, aes(change, fct_reorder(Area, change))) +
  geom_col(fill = "#1F6F8B") +
  facet_wrap(~Country, scales = "free", ncol = 1) +
  labs(title = "Which areas drove the growth?",
       subtitle = "Change in average finds per year, 2012-14 vs 2022-24",
       x = "Extra finds per year", y = NULL)
```

![](treasure_files/figure-gfm/growth-1.png)<!-- -->

``` r
top_growth %>%
  select(Country, Area, change, share) %>%
  kable(digits = 1,
        col.names = c("Country", "Area", "Extra finds per year", "% of country's net growth"))
```

| Country | Area                  | Extra finds per year | % of country’s net growth |
|:--------|:----------------------|---------------------:|--------------------------:|
| England | Hampshire             |                 60.0 |                      16.3 |
| England | Wiltshire and Swindon |                 41.3 |                      11.3 |
| England | Yorkshire, North      |                 34.0 |                       9.3 |
| England | Shropshire            |                 29.7 |                       8.1 |
| England | Oxfordshire           |                 24.7 |                       6.7 |
| Wales   | Powys                 |                 12.7 |                      24.5 |
| Wales   | The Vale of Glamorgan |                  7.0 |                      13.5 |
| Wales   | Denbighshire          |                  6.0 |                      11.6 |
| Wales   | Isle of Anglesey      |                  5.3 |                      10.3 |
| Wales   | Carmarthenshire       |                  3.7 |                       7.1 |

- **England:** Norfolk and Suffolk contributed little to the growth. The
  largest increases came from two neighbouring areas, Hampshire and
  Wiltshire and Swindon, which together account for about 28% of it.
- **Wales:** Powys and the Vale of Glamorgan were the two largest
  contributors, together accounting for about 38% of the growth.

## Did finds increase after the 2003 law change?

In 2003, the legal definition of treasure was widened to include
prehistoric base-metal hoards and prehistoric objects containing any
precious metal. I use an interrupted time series model to see whether
finds changed at that point.

``` r
law_data <- treasure_raw %>%
  filter(Year <= 2008) %>%
  group_by(Year) %>%
  summarise(total = sum(n)) %>%
  mutate(time = Year - 2003,
         post = if_else(Year >= 2003, 1, 0))

model_law <- lm(total ~ time * post, data = law_data)

tidy(model_law, conf.int = TRUE) %>%
  kable(digits = 3)
```

| term        | estimate | std.error | statistic | p.value | conf.low | conf.high |
|:------------|---------:|----------:|----------:|--------:|---------:|----------:|
| (Intercept) |  241.600 |    12.749 |    18.951 |   0.000 |  211.454 |   271.746 |
| time        |    5.600 |     3.844 |     1.457 |   0.189 |   -3.489 |    14.689 |
| post        |  190.019 |    15.490 |    12.267 |   0.000 |  153.392 |   226.646 |
| time:post   |   71.286 |     4.819 |    14.794 |   0.000 |   59.891 |    82.680 |

- **Before 2003** (`time`): finds were fairly flat, rising by about 5.6
  per year.
- **Expected in 2003** (`(Intercept)`): about 242 finds if the earlier
  trend had continued.
- **Jump in 2003** (`post`): about 190 more finds than expected.
- **After 2003** (`time` + `time:post`): finds rose by about 77 per
  year, which is 71 more per year than before.

``` r
law_data %>%
  mutate(fitted = predict(model_law)) %>%
  ggplot(aes(Year, total)) +
  geom_point(size = 2) +
  geom_line(aes(y = fitted, group = post), colour = "#1F6F8B", linewidth = 0.9) +
  geom_vline(xintercept = 2002.5, linetype = "dashed") +
  scale_x_continuous(breaks = seq(1998, 2008, 2)) +
  labs(title = "Reported treasure finds jumped in 2003",
       subtitle = "Dashed line = legal definition of treasure widened",
       x = NULL, y = "Total finds")
```

![](treasure_files/figure-gfm/law-plot-1.png)<!-- -->

The timing fits the law change, but this does not prove the law caused
the increase. The scheme for recording finds was also expanding around
then, which may help explain why finds kept climbing after the initial
jump.

## Source

Data curated by Nicola Rennie for [TidyTuesday, 22 December
2026](https://github.com/rfordatascience/tidytuesday/tree/main/data/2026/2026-12-22).
