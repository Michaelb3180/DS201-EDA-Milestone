README
================

# Section 10.3.3: Variation

## Question 1: Diamond dimensions

``` r
dimensions <- diamonds |>
  pivot_longer(cols = c(x, y, z), names_to = "dimension", values_to = "mm")

dimensions |>
  group_by(dimension) |>
  summarize(minimum = min(mm), median = median(mm), maximum = max(mm),
            zeros = sum(mm == 0), .groups = "drop")
```

    ## # A tibble: 3 × 5
    ##   dimension minimum median maximum zeros
    ##   <chr>       <dbl>  <dbl>   <dbl> <int>
    ## 1 x               0   5.7     10.7     8
    ## 2 y               0   5.71    58.9     7
    ## 3 z               0   3.53    31.8    20

``` r
ggplot(dimensions, aes(x = mm)) +
  geom_histogram(binwidth = 0.25, fill = "steelblue", color = "white") +
  facet_wrap(~dimension, ncol = 1) +
  labs(title = "Distributions of diamond dimensions", x = "Dimension (mm)", y = "Count")
```

![](README--1-_files/figure-gfm/dimensions-1.png)<!-- -->

``` r
ggplot(dimensions, aes(x = mm)) +
  geom_histogram(binwidth = 0.25, fill = "steelblue", color = "white") +
  facet_wrap(~dimension, ncol = 1) +
  coord_cartesian(xlim = c(0, 12)) +
  labs(title = "Typical diamond dimensions", x = "Dimension (mm)", y = "Count")
```

![](README--1-_files/figure-gfm/dimensions-2.png)<!-- -->

The distributions of x and y are similar, while z is generally smaller. This suggests that x and y measure the length and width of a diamond, and z measures its depth. The distributions alone do not clearly distinguish length from width, but the dataset documentation defines x as length, y as width and z as depth. Some dimensions are recorded as zero, which is not physically plausible. There are also unusually large values, particularly in y and z. These observations should be investigated before using the dimensions in further analysis.

## Question 2: Diamond prices

``` r
for (width in c(500, 100, 20)) {
  print(ggplot(diamonds, aes(x = price)) +
    geom_histogram(binwidth = width, fill = "steelblue", color = "white") +
    labs(title = paste("Diamond prices: bin width =", width),
         x = "Price (USD)", y = "Count"))
}
```

![](README--1-_files/figure-gfm/price-1.png)<!-- -->![](README--1-_files/figure-gfm/price-2.png)<!-- -->![](README--1-_files/figure-gfm/price-3.png)<!-- -->

``` r
ggplot(diamonds, aes(x = price)) +
  geom_histogram(binwidth = 10, boundary = 0, fill = "steelblue", color = "white") +
  coord_cartesian(xlim = c(1000, 2000)) +
  labs(title = "Diamond prices near $1,500", x = "Price (USD)", y = "Count")
```

![](README--1-_files/figure-gfm/price-4.png)<!-- -->

``` r
diamonds |>
  filter(price >= 1400, price < 1600) |>
  count(price_bin = floor(price / 10) * 10) |>
  complete(price_bin = seq(1400, 1590, 10), fill = list(n = 0))
```

    ## # A tibble: 20 × 2
    ##    price_bin     n
    ##        <dbl> <int>
    ##  1      1400   107
    ##  2      1410    98
    ##  3      1420    83
    ##  4      1430   183
    ##  5      1440    98
    ##  6      1450    20
    ##  7      1460     0
    ##  8      1470     0
    ##  9      1480     0
    ## 10      1490     0
    ## 11      1500     0
    ## 12      1510     0
    ## 13      1520     0
    ## 14      1530     0
    ## 15      1540    43
    ## 16      1550    75
    ## 17      1560    82
    ## 18      1570   101
    ## 19      1580    91
    ## 20      1590    71

Diamond prices are right-skewed, meaning that relatively inexpensive diamonds are more common than expensive ones. Smaller bin widths reveal details that are hidden by wider bins, including a noticeable gap in prices near \$1,500. This is an unexpected pattern that could reflect pricing practices or the process used to collect the data. The plots alone do not establish the cause.

## Question 3: Comparing 0.99 and 1 carat

``` r
carat_counts <- diamonds |>
  filter(carat %in% c(0.99, 1)) |>
  count(carat)
carat_counts
```

    ## # A tibble: 2 × 2
    ##   carat     n
    ##   <dbl> <int>
    ## 1  0.99    23
    ## 2  1     1558

``` r
ggplot(carat_counts, aes(x = factor(carat), y = n)) +
  geom_col(fill = "steelblue") +
  labs(title = "Number of diamonds at 0.99 and 1 carat", x = "Carat", y = "Count")
```

![](README--1-_files/figure-gfm/carat-counts-1.png)<!-- -->

There are 23 diamonds weighing 0.99 carat and 1558 diamonds weighing 1 carat. One possible explanation is that customers prefer the one-carat milestone and cutters may try to retain enough material to reach that weight because it can command a higher price. This is a possible explanation rather than a proven causal relationship.

## Question 4: Zooming into histograms

``` r
p <- ggplot(diamonds, aes(x = carat)) +
  geom_histogram(binwidth = 0.1, boundary = 0, fill = "steelblue", color = "white")
p + coord_cartesian(xlim = c(0.55, 1.55)) + labs(title = "Coordinate zoom: fixed bin width")
```

![](README--1-_files/figure-gfm/zoom-fixed-1.png)<!-- -->

``` r
p + xlim(0.55, 1.55) + labs(title = "Scale limits: fixed bin width")
```

    ## Warning: Removed 25946 rows containing non-finite outside the scale range
    ## (`stat_bin()`).

    ## Warning: Removed 2 rows containing missing values or values outside the scale range
    ## (`geom_bar()`).

![](README--1-_files/figure-gfm/zoom-fixed-2.png)<!-- -->

``` r
p_default <- ggplot(diamonds, aes(x = carat)) +
  geom_histogram(fill = "steelblue", color = "white")
p_default + coord_cartesian(xlim = c(0.55, 1.55)) + labs(title = "Coordinate zoom: default bins")
```

![](README--1-_files/figure-gfm/zoom-default-1.png)<!-- -->

``` r
p_default + xlim(0.55, 1.55) + labs(title = "Scale limits: default bins")
```

    ## Warning: Removed 25946 rows containing non-finite outside the scale range
    ## (`stat_bin()`).

    ## Warning: Removed 2 rows containing missing values or values outside the scale range
    ## (`geom_bar()`).

![](README--1-_files/figure-gfm/zoom-default-2.png)<!-- -->

``` r
p + coord_cartesian(ylim = c(0, 1000)) + labs(title = "Coordinate zoom on y-axis")
```

![](README--1-_files/figure-gfm/zoom-y-1.png)<!-- -->

``` r
p + ylim(0, 1000) + labs(title = "Scale limits on y-axis")
```

    ## Warning: Removed 13 rows containing missing values or values outside the scale range
    ## (`geom_bar()`).

![](README--1-_files/figure-gfm/zoom-y-2.png)<!-- -->

`coord_cartesian()` changes the visible plotting area without removing observations before the histogram is calculated. In contrast, `xlim()` removes observations outside the selected range before binning. If bin width is not specified, restricting the x scale can change the automatically calculated bin widths because the available range changes. Coordinate zoom can display part of a bar without changing its count, while scale limits can change boundary-bin counts or remove bars with edges outside the limits. Similarly, `ylim()` can remove bars whose heights exceed the limit, whereas coordinate zoom clips the visible portion. Coordinate zoom is therefore preferable when the goal is simply to inspect a smaller region. Warnings from scale limits in these examples are expected.

# Section 10.4.1: Unusual and missing values

## Question 1: Missing values in histograms and bar charts

``` r
example_data <- tibble(value = c(1, 2, 2, 3, NA_real_),
                       category = c("A", "B", "A", "B", NA_character_))
example_data
```

    ## # A tibble: 5 × 2
    ##   value category
    ##   <dbl> <chr>   
    ## 1     1 A       
    ## 2     2 B       
    ## 3     2 A       
    ## 4     3 B       
    ## 5    NA <NA>

``` r
ggplot(example_data, aes(x = value)) +
  geom_histogram(binwidth = 1, fill = "steelblue", color = "white") +
  labs(title = "Histogram with a missing numerical value", x = "Value", y = "Count")
```

    ## Warning: Removed 1 row containing non-finite outside the scale range
    ## (`stat_bin()`).

![](README--1-_files/figure-gfm/missing-plots-1.png)<!-- -->

``` r
ggplot(example_data, aes(x = category)) +
  geom_bar(fill = "steelblue") +
  labs(title = "Bar chart with a missing categorical value", x = "Category", y = "Count")
```

![](README--1-_files/figure-gfm/missing-plots-2.png)<!-- -->

Histograms exclude missing numerical observations because NA cannot be assigned to a numerical interval. A warning may be displayed. Bar charts with a discrete x-axis can display missing values as a separate NA category by default. This makes it possible to count missing observations even though their actual categories are unknown.

## Question 2: Using na.rm = TRUE

``` r
values <- c(2, 4, NA, 6)
mean(values)
```

    ## [1] NA

``` r
mean(values, na.rm = TRUE)
```

    ## [1] 4

``` r
sum(values)
```

    ## [1] NA

``` r
sum(values, na.rm = TRUE)
```

    ## [1] 12

By default, both mean() and sum() return NA when a vector contains a missing value. Setting na.rm = TRUE excludes the missing values from the calculation. In this example, the mean is 4 and the sum is 12 after excluding NA. This does not replace the missing value with zero or modify the original data.

## Question 3: Scheduled departure times and cancellations

``` r
flight_data <- flights |>
  mutate(cancelled = is.na(dep_time),
         scheduled_dep_time = sched_dep_time %/% 100 + (sched_dep_time %% 100) / 60)
flight_data |> count(cancelled)
```

    ## # A tibble: 2 × 2
    ##   cancelled      n
    ##   <lgl>      <int>
    ## 1 FALSE     328521
    ## 2 TRUE        8255

``` r
flight_plot <- ggplot(flight_data, aes(x = scheduled_dep_time, color = cancelled)) +
  geom_freqpoly(binwidth = 0.25, linewidth = 0.8) +
  labs(x = "Scheduled departure hour", y = "Number of flights", color = "Cancelled")
flight_plot + labs(title = "Scheduled departures by cancellation status")
```

![](README--1-_files/figure-gfm/flight-preparation-1.png)<!-- -->

``` r
flight_plot + facet_wrap(~cancelled, scales = "fixed") +
  labs(title = "Scheduled departures: fixed scales")
```

![](README--1-_files/figure-gfm/flight-facets-1.png)<!-- -->

``` r
flight_plot + facet_wrap(~cancelled, scales = "free_y") +
  labs(title = "Scheduled departures: free y-axis")
```

![](README--1-_files/figure-gfm/flight-facets-2.png)<!-- -->

``` r
flight_plot + facet_wrap(~cancelled, scales = "free_x") +
  labs(title = "Scheduled departures: free x-axis")
```

![](README--1-_files/figure-gfm/flight-facets-3.png)<!-- -->

``` r
flight_plot + facet_wrap(~cancelled, scales = "free") +
  labs(title = "Scheduled departures: free scales")
```

![](README--1-_files/figure-gfm/flight-facets-4.png)<!-- -->

The original frequency polygon is difficult to interpret because non-cancelled flights greatly outnumber cancelled flights. Faceting separates the two groups. Fixed scales preserve the comparison of absolute counts, but the cancelled-flight pattern is difficult to see. Free x-axis scales do not resolve the difference in counts. Free y-axis scales allow each group’s distribution to be seen more clearly while preserving the same time axis. Free scales also allow both axes to vary, which can make time comparisons less direct. I prefer free_y for comparing distribution shapes, while noting that the heights in different panels cannot be directly compared as absolute counts.
